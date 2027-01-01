module fortgfx_card
    !! One frame in main memory that the processor and the GPU paint together,
    !! for a window whose system takes pixels. Both paint only the tiles that
    !! changed (fortgfx_cpu). A small change costs the processor less than the
    !! way to the GPU and back, a large one goes to the GPU, which writes into
    !! the same memory. Textures and layers are those of gfx_cpu_t, and the GPU
    !! gets what is new of them when it needs them. When it stops to answer, the
    !! processor paints the same tiles and all later ones.
    use iso_c_binding, only: c_ptr, c_f_pointer, c_loc, c_int32_t
    use iso_fortran_env, only: int8, int32, int64
    use fortgfx_list, only: gfx_list_t, GFX_LAYER, GFX_TEXTURED, GFX_PIECE
    use fortgfx_cpu, only: gfx_cpu_t, cpu_find_changes, cpu_paint, cpu_work, texels_of, areas_of
    use fortgfx_vulkan, only: vkGetInstanceProcAddr
    use fortgfx_gpu, only: gfx_gpu_t, gpu_open_offscreen, gpu_close, gpu_resize, gpu_render, gpu_finish, &
        gpu_texture_make, gpu_texels_update, gpu_texture_release, gpu_layer_set, gpu_layer_release
    implicit none
    private
    public :: gfx_card_t, card_open, card_open_later, card_render, card_paint, card_paints, card_close

    integer, parameter :: LARGE_FRAMES = 3 ! before a GPU is opened for them, each within a second of the last
    ! Nanoseconds of a frame on the GPU: of itself, of each pixel that comes
    ! back and of each new texel. Measured with a GeForce RTX 5060 Ti that saves
    ! power, as it does when a frame comes now and then. Under full load it takes a
    ! tenth, but it needs 300 ms of that before it is as fast.
    real, parameter :: NS_FRAME = 600000.0, NS_BACK = 3.0, NS_TEXEL = 0.3

    type :: gfx_card_t
        logical :: active = .false. ! there is a GPU that helps
        !! The frame, (4, width, height). gfx_cpu_t%areas tells what changed.
        integer(int8), pointer, contiguous :: rgba(:, :, :) => null()
        !! The GPU paints what it finishes this many times faster than the CPU.
        real :: least_gain = 1.0
        integer :: frames = 0 ! that the GPU has painted
        type(gfx_gpu_t) :: gpu
        !! Large frames followed each other: a GPU is worth its start. The owner of
        !! a window that a GPU can draw on opens that one, and paints no more here.
        logical :: is_wanted = .false.
        logical, private :: opens_later = .false.
        integer, private :: large = 0
        integer(int64), private :: last_large = 0
        logical, private :: is_own = .false. ! rgba is memory of this module, not of the GPU
        integer(int64), allocatable, private :: textures(:), layers(:) ! versions that the GPU has
    end type gfx_card_t

contains

    logical function card_open(c, width, height) result(ok)
        type(gfx_card_t), intent(inout) :: c
        integer, intent(in) :: width, height
        c%opens_later = .false.
        ok = gpu_open_offscreen(c%gpu, width, height)
        c%active = ok
        if (.not. ok) call gpu_close(c%gpu)
        if (.not. allocated(c%textures)) allocate (c%textures(0), c%layers(0))
    end function card_open

    subroutine card_open_later(c)
        !! Opens the GPU once the program has painted some large frames, if the
        !! program brings the functions for it. Programs with small frames then
        !! cost neither its memory nor its start.
        type(gfx_card_t), intent(inout) :: c
        c%opens_later = associated(vkGetInstanceProcAddr)
    end subroutine card_open_later

    subroutine card_close(c)
        type(gfx_card_t), intent(inout) :: c
        if (c%active) call gpu_close(c%gpu)
        if (c%is_own) deallocate (c%rgba)
        if (allocated(c%textures)) deallocate (c%textures, c%layers)
        nullify (c%rgba)
        c%is_own = .false.
        c%active = .false.
        c%opens_later = .false.
        c%is_wanted = .false.
        c%large = 0
    end subroutine card_close

    subroutine card_render(c, r, list)
        !! The frame is in c%rgba, all of it. r%areas tells what changed.
        type(gfx_card_t), intent(inout) :: c
        type(gfx_cpu_t), intent(inout) :: r
        type(gfx_list_t), intent(in) :: list
        logical :: is_new
        is_new = .not. associated(c%rgba)
        if (.not. is_new) is_new = size(c%rgba, 2) /= list%width .or. size(c%rgba, 3) /= list%height
        if (is_new) call new_frame(c, list%width, list%height)
        call cpu_find_changes(r, list, is_new)
        if (r%nareas == 0) return
        if (is_for_gpu(c, r, list)) then
            if (is_painted_on_gpu(c, r, list)) return
        end if
        call cpu_paint(r, list, c_loc(c%rgba))
    end subroutine card_render

    subroutine card_paint(c, r, list, place)
        !! Paints what cpu_find_changes found into a frame that somebody else
        !! keeps, and that has all the rest. c%rgba is not used then.
        type(gfx_card_t), intent(inout) :: c
        type(gfx_cpu_t), intent(inout) :: r
        type(gfx_list_t), intent(in) :: list
        type(c_ptr), intent(in) :: place
        integer(int32), pointer, contiguous :: from(:, :), to(:, :)
        integer :: k, y
        integer(int8), pointer, contiguous :: pixels(:, :, :)
        if (r%nareas == 0) return
        if (.not. card_paints(c, r, list, pixels)) then
            call cpu_paint(r, list, place)
            return
        end if
        call c_f_pointer(c_loc(pixels), from, [list%width, list%height])
        call c_f_pointer(place, to, [list%width, list%height])
        do k = 1, r%nareas
            associate (a => r%areas(:, k))
                do y = a(2) + 1, a(2) + a(4)
                    to(a(1) + 1:a(1) + a(3), y) = from(a(1) + 1:a(1) + a(3), y)
                end do
            end associate
        end do
    end subroutine card_paint

    logical function card_paints(c, r, list, pixels) result(is_painted)
        !! The GPU was faster for what cpu_find_changes found and has painted
        !! r%areas of `pixels`. Otherwise this is for the processor.
        type(gfx_card_t), intent(inout) :: c
        type(gfx_cpu_t), intent(inout) :: r
        type(gfx_list_t), intent(in) :: list
        integer(int8), pointer, contiguous, intent(out) :: pixels(:, :, :)
        nullify (pixels)
        is_painted = .false.
        call drop_frame(c)
        if (.not. is_for_gpu(c, r, list)) return
        call fit_gpu(c, list%width, list%height)
        if (c%active) is_painted = is_painted_on_gpu(c, r, list)
        if (is_painted) call c_f_pointer(c%gpu%readback%mapped, pixels, [4, list%width, list%height])
    end function card_paints

    logical function is_for_gpu(c, r, list) result(answer)
        !! The GPU is there and is faster for this. It is opened once it is worth its start.
        type(gfx_card_t), intent(inout) :: c
        type(gfx_cpu_t), intent(in) :: r
        type(gfx_list_t), intent(in) :: list
        answer = cpu_work(r) > c%least_gain * gpu_work(c, r, list)
        if (.not. answer) return
        if (.not. (c%active .or. c%is_wanted)) call count_large(c)
        if (c%is_wanted .and. c%opens_later) call open_later(c, list%width, list%height)
        answer = c%active
    end function is_for_gpu

    subroutine count_large(c)
        type(gfx_card_t), intent(inout) :: c
        integer(int64) :: now, rate
        call system_clock(now, rate)
        if (now - c%last_large > rate) c%large = 0
        c%last_large = now
        c%large = c%large + 1
        c%is_wanted = c%large >= LARGE_FRAMES
    end subroutine count_large

    subroutine open_later(c, width, height)
        type(gfx_card_t), intent(inout) :: c
        integer, intent(in) :: width, height
        integer(int8), pointer, contiguous :: before(:, :, :)
        before => c%rgba
        if (.not. card_open(c, width, height)) return
        if (.not. associated(before)) return
        call c_f_pointer(c%gpu%readback%mapped, c%rgba, shape(before))
        c%rgba = before
        deallocate (before)
        c%is_own = .false.
    end subroutine open_later

    subroutine new_frame(c, width, height)
        type(gfx_card_t), intent(inout) :: c
        integer, intent(in) :: width, height
        call drop_frame(c)
        call fit_gpu(c, width, height)
        if (c%active) then
            call c_f_pointer(c%gpu%readback%mapped, c%rgba, [4, width, height])
        else
            allocate (c%rgba(4, width, height))
            c%is_own = .true.
        end if
    end subroutine new_frame

    subroutine drop_frame(c)
        type(gfx_card_t), intent(inout) :: c
        if (c%is_own) deallocate (c%rgba)
        nullify (c%rgba)
        c%is_own = .false.
    end subroutine drop_frame

    subroutine fit_gpu(c, width, height)
        type(gfx_card_t), intent(inout) :: c
        integer, intent(in) :: width, height
        if (.not. c%active) return
        if (c%gpu%width /= width .or. c%gpu%height /= height) call gpu_resize(c%gpu, width, height)
        c%active = c%gpu%active
        if (.not. c%active) call gpu_close(c%gpu)
    end subroutine fit_gpu

    logical function is_painted_on_gpu(c, r, list) result(is_painted)
        type(gfx_card_t), intent(inout) :: c
        type(gfx_cpu_t), intent(inout) :: r
        type(gfx_list_t), intent(in) :: list
        integer(int8), pointer, contiguous :: kept(:, :, :)
        type(c_ptr) :: place
        integer :: b, k
        is_painted = .false.
        call drop_released(c, r)
        do b = 1, list%nbatches
            associate (bt => list%batches(b))
                if (bt%count <= 0) cycle
                if (bt%kind == GFX_TEXTURED) then
                    if (.not. bring_texture(c, r, bt%texture)) return
                else if (bt%kind == GFX_PIECE) then
                    associate (texture => list%pieces(bt%layer)%texture)
                        do k = 1, bt%count
                            if (k > 1) then
                                if (texture(k) == texture(k - 1)) cycle
                            end if
                            if (.not. bring_texture(c, r, texture(k))) return
                        end do
                    end associate
                else if (bt%kind == GFX_LAYER) then
                    if (.not. bring_layer(c, r, bt%layer)) return
                end if
            end associate
        end do
        is_painted = gpu_render(c%gpu, list, r%areas(:, :r%nareas))
        if (is_painted) is_painted = gpu_finish(c%gpu, place)
        if (is_painted) then
            c%frames = c%frames + 1
            return
        end if
        ! It is lost, and its memory with it
        c%active = .false.
        if (.not. associated(c%rgba)) then
            call gpu_close(c%gpu)
            return
        end if
        allocate (kept(4, list%width, list%height))
        kept = c%rgba
        c%rgba => kept
        c%is_own = .true.
        call gpu_close(c%gpu)
    end function is_painted_on_gpu

    real function gpu_work(c, r, list) result(ns)
        !! About the time that the GPU takes for the same, in nanoseconds.
        type(gfx_card_t), intent(in) :: c
        type(gfx_cpu_t), intent(in) :: r
        type(gfx_list_t), intent(in) :: list
        logical :: counted(0:merge(size(r%textures), 0, allocated(r%textures))) ! each texture once
        integer :: k, j
        ns = NS_FRAME
        do k = 1, r%nareas
            ns = ns + NS_BACK * real(r%areas(3, k)) * real(r%areas(4, k))
        end do
        if (.not. (allocated(c%textures) .and. allocated(r%textures))) return
        counted = .false.
        do k = 1, list%nbatches
            select case (list%batches(k)%kind)
            case (GFX_TEXTURED)
                call count_texture(list%batches(k)%texture)
            case (GFX_PIECE)
                do j = 1, list%batches(k)%count
                    call count_texture(list%pieces(list%batches(k)%layer)%texture(j))
                end do
            end select
        end do
    contains
        subroutine count_texture(id)
            integer, intent(in) :: id
            if (id < 1 .or. id > ubound(counted, 1)) return
            if (counted(id)) return
            counted(id) = .true.
            ns = ns + NS_TEXEL * real(news_of(c, r, id))
        end subroutine count_texture
    end function gpu_work

    integer(int64) function news_of(c, r, id) result(pixels)
        !! Texels that the GPU does not have yet, counted in whole tiles.
        type(gfx_card_t), intent(in) :: c
        type(gfx_cpu_t), intent(in) :: r
        integer, intent(in) :: id
        pixels = 0
        if (.not. is_texture(r, id)) return
        associate (t => r%textures(id))
            pixels = int(count(t%version > version_of(c%textures, id)), int64) * t%width * t%height / size(t%version)
        end associate
    end function news_of

    pure logical function is_texture(r, id)
        type(gfx_cpu_t), intent(in) :: r
        integer, intent(in) :: id
        is_texture = .false.
        if (.not. allocated(r%textures)) return
        if (id < 1 .or. id > size(r%textures)) return
        is_texture = r%textures(id)%width > 0
    end function is_texture

    pure integer(int64) function version_of(versions, id)
        !! 0: the GPU has nothing of it.
        integer(int64), intent(in) :: versions(:)
        integer, intent(in) :: id
        version_of = 0
        if (id >= 1 .and. id <= size(versions)) version_of = versions(id)
    end function version_of

    subroutine note_version(versions, id, version)
        integer(int64), allocatable, intent(inout) :: versions(:)
        integer, intent(in) :: id
        integer(int64), intent(in) :: version
        integer(int64), allocatable :: more(:)
        if (id > size(versions)) then
            allocate (more(2 * id), source=0_int64)
            more(:size(versions)) = versions
            call move_alloc(more, versions)
        end if
        versions(id) = version
    end subroutine note_version

    subroutine drop_released(c, r)
        !! What the program no longer has goes from the GPU as well.
        type(gfx_card_t), intent(inout) :: c
        type(gfx_cpu_t), intent(in) :: r
        integer :: k
        do k = 1, size(c%textures)
            if (c%textures(k) == 0) cycle
            if (is_texture(r, k)) then
                if (r%textures(k)%width == c%gpu%textures(k)%width .and. &
                    r%textures(k)%height == c%gpu%textures(k)%height) cycle
            end if
            call gpu_texture_release(c%gpu, k)
            c%textures(k) = 0
        end do
        do k = 1, size(c%layers)
            if (c%layers(k) == 0) cycle
            if (r%layers(k)%count > 0) cycle
            call gpu_layer_release(c%gpu, k)
            c%layers(k) = 0
        end do
    end subroutine drop_released

    logical function bring_texture(c, r, id) result(ok)
        type(gfx_card_t), intent(inout) :: c
        type(gfx_cpu_t), intent(in) :: r
        integer, intent(in) :: id
        integer(c_int32_t), pointer, contiguous :: texels(:, :)
        integer, allocatable :: areas(:, :)
        integer :: k, n
        ok = .not. is_texture(r, id) ! then nothing is drawn with it
        if (ok) return
        associate (t => r%textures(id))
            ok = version_of(c%textures, id) >= t%newest
            if (ok) return
            call texels_of(t, texels)
            if (.not. associated(texels)) return
            if (version_of(c%textures, id) == 0) then
                if (.not. gpu_texture_make(c%gpu, id, t%width, t%height)) return
            end if
            call areas_of(t%version > version_of(c%textures, id), t%width, t%height, areas, n)
            do k = 1, n
                if (.not. gpu_texels_update(c%gpu, id, areas(:, k), texels)) return
            end do
            call note_version(c%textures, id, t%newest)
        end associate
        ok = .true.
    end function bring_texture

    logical function bring_layer(c, r, id) result(ok)
        type(gfx_card_t), intent(inout) :: c
        type(gfx_cpu_t), intent(in) :: r
        integer, intent(in) :: id
        ok = .true.
        if (.not. allocated(r%layers)) return
        if (id < 1 .or. id > size(r%layers)) return
        associate (l => r%layers(id))
            if (l%count == 0 .or. version_of(c%layers, id) == l%version) return
            call gpu_layer_set(c%gpu, id, l%shapes, l%count)
            ok = c%gpu%layers(id)%count == l%count
            if (ok) call note_version(c%layers, id, l%version)
        end associate
    end function bring_layer
end module fortgfx_card
