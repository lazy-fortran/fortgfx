program test_render
    !! One frame with every primitive: the CPU renderer gives the expected
    !! pixels where they are exact; the Vulkan renderer, offscreen, agrees with
    !! the CPU renderer within rounding (where a GPU is present).
    use iso_c_binding, only: c_float, c_f_pointer, c_int32_t, c_int64_t, c_loc
    use iso_fortran_env, only: int8
    use fortgfx_list
    use fortgfx_cpu
    use fortgfx_gpu
    implicit none
    integer, parameter :: W = 160, H = 120
    ! Largest per-channel difference GPU against CPU, and the share of pixels
    ! allowed above 2 levels (antialiased edges of curves).
    integer, parameter :: MAX_DIFF = 8
    real, parameter :: MAX_ROUGH = 0.01
    type(gfx_list_t) :: list
    type(gfx_cpu_t) :: cpu
    type(gfx_gpu_t) :: gpu
    integer(int8), allocatable :: tex(:, :, :), gpu_px(:, :, :)
    integer :: failures, checked, t_cpu, t_gpu, l_cpu, l_gpu, worst, rough
    real(c_float) :: layer(16, 3), view(12)
    character(len=256) :: need

    failures = 0
    checked = 0
    allocate (tex(4, 4, 4))
    call checker_texture(tex)
    layer(:, 1) = real([10.0, 10.0, 30.0, 20.0, 1.0, 0.0, 0.0, 1.0, 0.0, 0.0, 1.0, 1.0, 0.0, &
        2.0, 1.0, 0.0], c_float)
    layer(:, 2) = real([20.0, 5.0, 6.0, 0.0, 0.0, 0.5, 0.0, 1.0, 0.0, 0.5, 0.0, 1.0, 0.0, 0.0, &
        2.0, 0.0], c_float)
    layer(:, 3) = real([5.0, 25.0, 4.0, 0.0, 0.9, 0.5, 0.1, 0.8, 0.9, 0.5, 0.1, 0.8, 0.0, 0.0, &
        2.0, 0.0], c_float)

    t_cpu = cpu_texture_create(cpu, 4, 4)
    call cpu_texture_update(cpu, t_cpu, 0, 0, tex)
    l_cpu = 1
    call cpu_layer_set(cpu, l_cpu, layer, 3)
    call build(list, t_cpu, l_cpu)
    call cpu_render(cpu, list)
    call check_cpu_pixels()
    call check_band_seams()
    call check_own_size()
    call check_transparent_tile()
    call check_opaque_by_word()
    call check_changed_tiles()
    call check_small_change()
    call check_covered()
    call check_layer_twice()
    call check_moved_clip()

    call get_environment_variable("FORTGFX_REQUIRE_GPU", need)
    if (gpu_open_offscreen(gpu, W, H)) then
        write (*, '(a)') "GPU: " // gpu_device_name(gpu)
        t_gpu = gpu_texture_create(gpu, 4, 4)
        call gpu_texture_update(gpu, t_gpu, 0, 0, tex)
        l_gpu = 1
        call gpu_layer_set(gpu, l_gpu, layer, 3)
        call build(list, t_gpu, l_gpu)
        call check(gpu_render(gpu, list), "GPU renders")
        call gpu_read(gpu, gpu_px)
        worst = maxval(abs(u8(gpu_px) - u8(cpu%rgba)))
        rough = count(any(abs(u8(gpu_px) - u8(cpu%rgba)) > 2, dim=1))
        write (*, '(a, i0, a, i0, a)') "GPU against CPU: largest difference ", worst, ", ", &
            rough, " pixels above 2"
        call check(worst <= MAX_DIFF .and. rough <= MAX_ROUGH * W * H, &
            "GPU frame equals the CPU frame within rounding")
        call gpu_close(gpu)
        call check_uploads_between_frames()
        call check_growing_list()
    else
        write (*, '(a)') "no Vulkan device: the GPU comparison did not run"
        call check(len_trim(need) == 0, "a GPU is required (FORTGFX_REQUIRE_GPU)")
    end if
    write (*, '(a, i0, a, i0, a)') "render: ", checked, " checks, ", failures, " failures"
    if (failures > 0) error stop 1

contains

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        checked = checked + 1
        if (ok) return
        failures = failures + 1
        write (*, '(a)') "FAIL: " // what
    end subroutine check

    subroutine check_changed_tiles()
        !! 600 frames that differ by some shapes, pictures, clips and texels: a
        !! renderer that paints what changed has the same pixels as a new one,
        !! and outside the areas that it names nothing is other than before.
        !! From frame 300 on it does not have a copy of the texels any more.
        integer, parameter :: N = 24
        type(gfx_cpu_t) :: kept, new
        type(gfx_list_t) :: l
        real :: things(10, N), x(10)
        integer(int8), target :: t(4, 70, 50)
        integer(int8) :: piece(4, 9, 7)
        integer(c_int32_t), pointer, contiguous :: texels(:, :)
        integer(int8), allocatable :: before(:, :, :)
        integer :: frame, k, wrong, outside, seed_size, tk, tn, at(2)
        call random_seed(size=seed_size)
        call random_seed(put=[(4711 + 37 * k, k = 1, seed_size)])
        call random_number(things)
        call random_bytes(t)
        call c_f_pointer(c_loc(t), texels, [70, 50])
        tk = cpu_texture_create(kept, 70, 50)
        call cpu_texture_update(kept, tk, 0, 0, t)
        call cpu_layer_set(kept, 1, layer, 3)
        wrong = 0
        outside = 0
        do frame = 1, 600
            call random_number(x)
            k = 1 + int(x(8) * N)
            if (mod(frame, 3) == 0) call random_number(things(:, k))
            if (mod(frame, 3) > 0) things(1 + int(x(9) * 10), k) = x(10)      ! one number alone
            if (mod(frame, 4) == 0) then
                call random_bytes(piece)
                at = int(x(1:2) * [62, 44])
                t(:, at(1) + 1:at(1) + 9, at(2) + 1:at(2) + 7) = piece
                if (frame < 300) call cpu_texture_update(kept, tk, at(1), at(2), piece)
                if (frame >= 300) call cpu_texture_share(kept, tk, texels, reshape([at, 9, 7], [4, 1]))
            end if
            if (mod(frame, 100) == 0) call cpu_layer_set(kept, 1, 0.9 * layer, 3 - mod(frame / 100, 2))
            call scene(l, things, N, tk)
            if (allocated(kept%rgba)) before = kept%rgba
            call cpu_render(kept, l)
            if (allocated(before)) outside = outside + changed_outside(kept, before)
            new = gfx_cpu_t()
            tn = cpu_texture_create(new, 70, 50)
            call cpu_texture_update(new, tn, 0, 0, t)
            if (frame < 100) call cpu_layer_set(new, 1, layer, 3)
            if (frame >= 100) call cpu_layer_set(new, 1, 0.9 * layer, 3 - mod(frame / 100, 2))
            call cpu_render(new, l)
            wrong = wrong + count(kept%rgba /= new%rgba)
        end do
        call check(wrong == 0, "what changed is painted as in a new frame")
        call check(outside == 0, "the areas hold all that changed")
    end subroutine check_changed_tiles

    subroutine scene(l, things, n, texture)
        type(gfx_list_t), intent(inout) :: l
        integer, intent(in) :: n, texture
        real, intent(in) :: things(10, n)
        real :: q(10), corner(2), far(2), uv(4)
        integer :: k, clip(4)
        call gfx_list_reset(l, 200, 150, [0.2, 0.4, 0.6, 1.0])
        do k = 1, n
            q = things(:, k)
            clip = [0, 0, 200, 150]
            if (k > 12) clip = [int(80 * q(7)), int(60 * q(8)), 30 + int(90 * q(9)), 30 + int(70 * q(10))]
            corner = q(1:2) * [200, 150] - 20.0
            if (mod(k, 2) == 0) corner = aint(corner)
            far = corner + 4.0 + 60.0 * q(3:4)
            select case (mod(k, 6))
            case (0)
                call gfx_add_shape(l, clip, [corner, aint(far - corner)], [q(5:7), 1.0], [q(6:8), 1.0], &
                    [0.0, 0.0, 0.0, 0.0])
            case (1)
                call gfx_add_shape(l, clip, [corner, far - corner], [q(5:7), q(8)], [q(6:8), 1.0], &
                    [6.0 * q(5), 3.0 * q(6), 0.0, 0.0])
            case (2)
                call gfx_add_shape(l, clip, [corner, far], [q(5:7), 1.0], [q(6:8), 0.7], &
                    [0.0, 1.0 + 5.0 * q(5), 1.0, 0.0])
            case (3)
                call gfx_add_shape(l, clip, [corner, 40.0 * q(3), 0.0], [q(5:7), 0.8], [q(5:7), 0.8], &
                    [0.0, 0.0, 2.0, 0.0])
            case (4)
                uv = [0.0, 0.0, 1.0, 1.0]
                if (q(5) > 0.5) uv = [0.6 * q(6), 0.6 * q(7), 0.6 * q(6) + 0.3, 0.6 * q(7) + 0.4]
                if (q(5) > 0.8) far = corner + [70.0, 50.0]
                call gfx_add_quad(l, clip, texture, q(8) > 0.5, reshape([corner, far(1), corner(2), far, &
                    corner(1), far(2)], [2, 4]), reshape([uv(1:2), uv(3), uv(2), uv(3:4), uv(1), uv(4)], &
                    [2, 4]), [1.0, 1.0, 1.0, merge(1.0, q(6), q(7) > 0.5)])
            case (5)                                                    ! turned
                call gfx_add_quad(l, clip, texture, .true., reshape([corner, far(1), corner(2) + 9.0, far, &
                    corner(1) - 7.0, far(2)], [2, 4]), reshape([0.0, 0.0, 1.0, 0.0, 1.0, 1.0, 0.0, 1.0], &
                    [2, 4]), [q(5:7), 1.0])
            end select
        end do
        call gfx_add_layer(l, [100, 60, 80, 70], 1, 2, real([200.0, 150.0, 0.0, 0.0, 1.0, &
            100.0 + 9.0 * things(1, 1), 60.0, 1.0, 0.0, 1.0, 0.0, 0.0], c_float))
    end subroutine scene

    subroutine check_moved_clip()
        !! Each edge of a clip moves by one pixel, within a tile.
        type(gfx_cpu_t) :: r
        type(gfx_list_t) :: l
        integer :: k, clip(4), x, y
        logical :: ok
        ok = .true.
        do k = 0, 4
            clip = [40, 41, 60, 61]
            if (k > 0) clip(k) = clip(k) + 1
            call gfx_list_reset(l, 160, 120, [0.0, 0.0, 0.0, 1.0])
            call gfx_add_shape(l, clip, [0.0, 0.0, 160.0, 120.0], [1.0, 1.0, 1.0, 1.0], &
                [0.0, 0.0, 0.0, 0.0], [0.0, 0.0, 0.0, 0.0])
            call cpu_render(r, l)
            do y = 0, 119
                do x = 0, 159
                    ok = ok .and. ((r%rgba(1, x + 1, y + 1) /= 0_int8) .eqv. (x >= clip(1) .and. &
                        x < clip(1) + clip(3) .and. y >= clip(2) .and. y < clip(2) + clip(4)))
                end do
            end do
        end do
        call check(ok, "each edge of a clip")
    end subroutine check_moved_clip

    integer function changed_outside(r, before) result(n)
        type(gfx_cpu_t), intent(in) :: r
        integer(int8), intent(in) :: before(:, :, :)
        logical :: inside(size(before, 2), size(before, 3))
        integer :: k
        inside = .false.
        do k = 1, r%nareas
            associate (a => r%areas(:, k))
                inside(a(1) + 1:a(1) + a(3), a(2) + 1:a(2) + a(4)) = .true.
            end associate
        end do
        n = count(any(before /= r%rgba, dim=1) .and. .not. inside)
    end function changed_outside

    subroutine random_bytes(b)
        integer(int8), intent(out) :: b(:, :, :)
        real :: x(size(b, 1), size(b, 2), size(b, 3))
        call random_number(x)
        b = int(int(256 * x) - 128, int8)
        where (x < 0.3) b = -1_int8
    end subroutine random_bytes

    subroutine check_small_change()
        !! A letter more, the same picture again and one other texel paint a few
        !! tiles, and the same frame again none.
        type(gfx_cpu_t) :: r
        type(gfx_list_t) :: l
        integer(int8) :: t(4, 640, 480)
        integer :: id, k
        t = -1_int8
        id = cpu_texture_create(r, 640, 480)
        do k = 1, 5
            if (k == 4) t(1, 300, 200) = 0_int8
            call cpu_texture_update(r, id, 0, 0, t)
            call gfx_list_reset(l, 800, 600, [0.0, 0.0, 0.0, 1.0])
            call gfx_add_quad(l, [0, 0, 800, 600], id, .false., reshape([10.0, 10.0, 650.0, 10.0, 650.0, &
                490.0, 10.0, 490.0], [2, 4]), reshape([0.0, 0.0, 1.0, 0.0, 1.0, 1.0, 0.0, 1.0], [2, 4]), &
                [1.0, 1.0, 1.0, 1.0])
            if (k >= 3) call gfx_add_shape(l, [0, 0, 800, 600], [700.0, 550.0, 8.0, 14.0], &
                [1.0, 0.0, 0.0, 1.0], [0.0, 0.0, 0.0, 0.0], [0.0, 0.0, 0.0, 0.0])
            call cpu_render(r, l)
            select case (k)
            case (1)
                call check(sum(r%areas(3, :r%nareas) * r%areas(4, :r%nareas)) == 800 * 600, "first frame whole")
            case (2, 5)
                call check(r%nareas == 0, "same frame again")
            case (3)
                call check(sum(r%areas(3, :r%nareas) * r%areas(4, :r%nareas)) <= 2048, "one shape more")
            case (4)
                call check(sum(r%areas(3, :r%nareas) * r%areas(4, :r%nareas)) <= 4096, "one other texel")
                call check(all(r%rgba(1:3, 310, 210) == [0_int8, -1_int8, -1_int8]), "the other texel is there")
            end select
        end do
    end subroutine check_small_change

    subroutine check_layer_twice()
        !! The same layer in two views in one list.
        type(gfx_cpu_t) :: r
        type(gfx_list_t) :: l
        real(c_float) :: shapes(16, 1), view(12)
        shapes(:, 1) = [20.0, 20.0, 10.0, 0.0, 1.0, 0.0, 0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 2.0, 0.0]
        call cpu_layer_set(r, 1, shapes, 1)
        call gfx_list_reset(l, 300, 200, [0.0, 0.0, 0.0, 1.0])
        view = [300.0, 200.0, 0.0, 0.0, 1.0, 0.0, 0.0, 1.0, 0.0, 1.0, 0.0, 0.0]
        call gfx_add_layer(l, [0, 0, 300, 200], 1, 1, view)
        view(6:7) = [200.0, 100.0]
        call gfx_add_layer(l, [0, 0, 300, 200], 1, 1, view)
        call cpu_render(r, l)
        call check(all(rgb(r%rgba, 20, 20) == [255, 0, 0]) .and. all(rgb(r%rgba, 220, 120) == [255, 0, 0]), &
            "one layer in two places")
    end subroutine check_layer_twice

    subroutine check_covered()
        !! A change below an opaque window with round corners paints only what
        !! can be seen, and it is there when the window goes.
        type(gfx_cpu_t) :: r, new
        type(gfx_list_t) :: l
        integer :: k
        do k = 1, 4
            call gfx_list_reset(l, 640, 480, [0.0, 0.0, 0.0, 1.0])
            call gfx_add_shape(l, [0, 0, 640, 480], [200.0, 200.0, 40.0, 40.0], &
                [merge(1.0, 0.0, k == 1), 1.0, 0.0, 1.0], [0.0, 0.0, 0.0, 0.0], [0.0, 0.0, 0.0, 0.0])
            if (k == 3) call gfx_add_shape(l, [0, 0, 640, 480], [90.0, 90.0, 40.0, 40.0], &
                [1.0, 1.0, 1.0, 0.5], [0.0, 0.0, 0.0, 0.0], [0.0, 0.0, 0.0, 0.0])
            if (k < 4) call gfx_add_shape(l, [0, 0, 640, 480], [100.0, 100.0, 400.0, 300.0], &
                [0.0, 0.0, 1.0, 1.0], [1.0, 1.0, 1.0, 1.0], [12.0, 1.0, 0.0, 0.0])
            call cpu_render(r, l)
            if (k == 2) call check(r%nareas == 0, "a change below an opaque window paints nothing")
            if (k == 3) call check(r%nareas > 0, "a change that looks out below its corner is painted")
            new = gfx_cpu_t()
            call cpu_render(new, l)
            call check(all(r%rgba == new%rgba), "as painted from nothing")
        end do
        call check(all(rgb(r%rgba, 220, 220) == [0, 255, 0]), "what was covered is there with its last colour")
    end subroutine check_covered

    subroutine check_uploads_between_frames()
        !! Texture uploads made right after a frame is submitted, while the GPU
        !! may still copy that frame's uploads, arrive intact (a glyph atlas
        !! grows this way): 48 tiles prepared first, then one uploaded per frame
        !! with no other work between submitting and uploading.
        integer, parameter :: TS = 128, N = 48
        type(gfx_gpu_t) :: g
        type(gfx_cpu_t) :: c
        type(gfx_list_t) :: l
        integer(int8), allocatable :: tiles(:, :, :, :), px(:, :, :)
        integer :: tg, tc, k, x, y, side, v(4)
        side = 8 * TS
        if (.not. gpu_open_offscreen(g, side, side)) return
        tg = gpu_texture_create(g, side, side)
        tc = cpu_texture_create(c, side, side)
        allocate (tiles(4, TS, TS, N))
        do k = 1, N
            do y = 1, TS
                do x = 1, TS
                    v = [mod(x * k, 256), mod(y * 3 + k, 256), mod(x + y + 17 * k, 256), 255]
                    tiles(:, x, y, k) = int(v - 256 * merge(1, 0, v > 127), int8)
                end do
            end do
        end do
        call gfx_list_reset(l, side, side, [0.0, 0.0, 0.0, 1.0])
        call gfx_add_quad(l, [0, 0, side, side], tg, .false., reshape([0.0, 0.0, real(side), &
            0.0, real(side), real(side), 0.0, real(side)], [2, 4]), reshape([0.0, 0.0, 1.0, &
            0.0, 1.0, 1.0, 0.0, 1.0], [2, 4]), [1.0, 1.0, 1.0, 1.0])
        do k = 1, N
            x = mod(k - 1, 8) * TS
            y = ((k - 1) / 8) * TS
            call gpu_texture_update(g, tg, x, y, tiles(:, :, :, k))
            call cpu_texture_update(c, tc, x, y, tiles(:, :, :, k))
            if (.not. gpu_render(g, l)) exit
        end do
        call gpu_read(g, px)
        l%batches(1)%texture = tc
        call cpu_render(c, l)
        ! Below the last row of tiles nothing was ever uploaded, and that is undefined.
        call check(all(px(:, :, :N / 8 * TS) == c%rgba(:, :, :N / 8 * TS)), "uploads between frames arrive intact")
        call gpu_close(g)
    end subroutine check_uploads_between_frames

    subroutine check_growing_list()
        !! One more quad in each frame, as when somebody types: its buffers double instead of being made anew.
        type(gfx_gpu_t) :: g
        type(gfx_list_t) :: l
        integer, parameter :: FRAMES = 40, QUADS = 600
        integer :: k, n, made
        integer(c_int64_t) :: before
        real :: x
        if (.not. gpu_open_offscreen(g, W, H)) return
        made = 0
        before = 0
        do k = 1, FRAMES
            call gfx_list_reset(l, W, H, [0.0, 0.0, 0.0, 1.0])
            do n = 1, QUADS + k
                x = mod(n, W - 4)
                call gfx_add_shape(l, [0, 0, W, H], [x, 10.0, 3.0, 3.0], [1.0, 1.0, 1.0, 1.0], [0.0, 0.0, 0.0, 0.0], &
                    [0.0, 0.0, 0.0, 0.0])
                call gfx_add_quad(l, [0, 0, W, H], 0, .false., reshape([x, 20.0, x + 3, 20.0, x + 3, 23.0, x, 23.0], &
                    [2, 4]), reshape([0.0, 0.0, 1.0, 0.0, 1.0, 1.0, 0.0, 1.0], [2, 4]), [1.0, 1.0, 1.0, 1.0])
            end do
            if (.not. gpu_render(g, l)) exit
            if (g%verts%size /= before) made = made + 1
            before = g%verts%size
        end do
        call check(k > FRAMES .and. made <= 2, "the buffers of a growing list double")
        call gpu_close(g)
    end subroutine check_growing_list

    subroutine checker_texture(t)
        integer(int8), intent(out) :: t(4, 4, 4)
        integer :: x, y
        do y = 1, 4
            do x = 1, 4
                if (mod(x + y, 2) == 0) then
                    t(:, x, y) = int([-1, 0, 0, -1], int8) ! red, opaque
                else
                    t(:, x, y) = int([0, 0, -1, -128], int8) ! blue, half
                end if
            end do
        end do
    end subroutine checker_texture

    subroutine build(list, texture, layer_id)
        type(gfx_list_t), intent(inout) :: list
        integer, intent(in) :: texture, layer_id
        integer :: full(4)
        full = [0, 0, W, H]
        call gfx_list_reset(list, W, H, [0.75, 0.75, 0.75, 1.0])
        ! Plain, rounded with border, half-pixel border, checker.
        call gfx_add_shape(list, full, [4.0, 4.0, 30.0, 12.0], [0.0, 0.0, 0.5, 1.0], &
            [0.0, 0.0, 0.0, 0.0], [0.0, 0.0, 0.0, 0.0])
        call gfx_add_shape(list, full, [40.0, 4.0, 40.0, 24.0], [1.0, 1.0, 1.0, 1.0], &
            [0.1, 0.4, 0.8, 1.0], [6.0, 2.0, 0.0, 0.0])
        call gfx_add_shape(list, full, [90.0, 4.5, 30.0, 20.0], [1.0, 1.0, 0.0, 0.5], &
            [0.0, 0.0, 0.0, 1.0], [0.0, 1.5, 0.0, 0.0])
        call gfx_add_shape(list, full, [130.0, 4.0, 20.0, 20.0], [1.0, 1.0, 1.0, 1.0], &
            [0.0, 0.0, 0.0, 1.0], [0.0, 0.0, 0.0, 1.0])
        ! Clipped shapes: a line with a gradient and a disc, in world units.
        view = real([160.0, 120.0, 0.0, 0.0, 2.0, 10.0, 40.0, 2.0, 3.0, 1.0, 0.0, 0.0], &
            c_float)
        call gfx_add_shape(list, [5, 35, 70, 40], [0.0, 0.0, 40.0, 15.0], [1.0, 0.0, 0.0, 1.0], &
            [0.0, 0.0, 1.0, 1.0], [0.0, 3.0, 1.0, 0.0], view)
        call gfx_add_shape(list, [5, 35, 70, 40], [25.0, 5.0, 8.0, 0.0], [0.0, 0.6, 0.0, 0.7], &
            [0.0, 0.6, 0.0, 0.7], [0.0, 0.0, 2.0, 1.0], view)
        ! A retained layer under another view.
        view = real([160.0, 120.0, 0.0, 0.0, 1.0, 90.0, 40.0, 1.0, 2.0, 1.0, 0.0, 0.0], &
            c_float)
        call gfx_add_layer(list, full, layer_id, 3, view)
        ! Textured quads: the 4x4 texture enlarged, nearest and bilinear.
        call gfx_add_quad(list, full, texture, .false., reshape([10.0, 80.0, 42.0, 80.0, 42.0, &
            112.0, 10.0, 112.0], [2, 4]), reshape([0.0, 0.0, 1.0, 0.0, 1.0, 1.0, 0.0, 1.0], &
            [2, 4]), [1.0, 1.0, 1.0, 1.0])
        call gfx_add_quad(list, full, texture, .true., reshape([50.0, 80.0, 82.0, 80.0, 82.0, &
            112.0, 50.0, 112.0], [2, 4]), reshape([0.0, 0.0, 1.0, 0.0, 1.0, 1.0, 0.0, 1.0], &
            [2, 4]), [1.0, 1.0, 1.0, 0.8])
    end subroutine build

    subroutine check_own_size()
        !! A picture at its own size is copied. A tint too weak to change any
        !! value takes the way through the sampler, which gives the same pixels.
        type(gfx_list_t) :: l
        type(gfx_cpu_t) :: c
        integer(int8) :: picture(4, 50, 70), copied(4, 80, 100)
        integer :: k, x, y, t
        logical :: linear
        do y = 1, 70
            do x = 1, 50
                picture(:, x, y) = int([5 * x, 3 * y, x + y, merge(255, 7 * x * y, y > 40)], int8)
            end do
        end do
        t = cpu_texture_create(c, 50, 70)
        call cpu_texture_update(c, t, 0, 0, picture)
        do k = 0, 1
            linear = k == 1
            call own_size(l, t, linear, 1.0)
            call cpu_render(c, l)
            copied = c%rgba
            call check(all(copied(:, 15:30, 70) == picture(:, 9:24, 51)), "each texel at its pixel")
            call own_size(l, t, linear, 1.0 - 1e-6)
            call cpu_render(c, l)
            call check(all(c%rgba == copied), "copied as sampled")
        end do
    end subroutine check_own_size

    subroutine own_size(l, texture, linear, tint)
        type(gfx_list_t), intent(inout) :: l
        integer, intent(in) :: texture
        logical, intent(in) :: linear
        real, intent(in) :: tint
        call gfx_list_reset(l, 80, 100, [0.2, 0.5, 0.75, 1.0])
        call gfx_add_quad(l, [10, 25, 30, 60], texture, linear, reshape([6.0, 19.0, 56.0, 19.0, 56.0, 89.0, 6.0, &
            89.0], [2, 4]), reshape([0.0, 0.0, 1.0, 0.0, 1.0, 1.0, 0.0, 1.0], [2, 4]), [tint, tint, tint, 1.0])
    end subroutine own_size

    subroutine check_transparent_tile()
        !! A tile whose texels are all transparent leaves the pixels below
        !! unchanged, also where a whole tile would be copied at once.
        type(gfx_list_t) :: l
        type(gfx_cpu_t) :: c
        integer(int8) :: picture(4, 40, 40), below(4, 80, 100)
        integer :: t
        picture = 0_int8
        picture(1:3, :, :) = 9_int8        ! a colour that must not appear
        t = cpu_texture_create(c, 40, 40)
        call cpu_texture_update(c, t, 0, 0, picture)
        call gfx_list_reset(l, 80, 100, [0.2, 0.5, 0.75, 1.0])
        call cpu_render(c, l)
        below = c%rgba
        call gfx_add_quad(l, [0, 0, 80, 100], t, .false., reshape([0.0, 0.0, 40.0, 0.0, 40.0, &
            40.0, 0.0, 40.0], [2, 4]), reshape([0.0, 0.0, 1.0, 0.0, 1.0, 1.0, 0.0, 1.0], [2, 4]), &
            [1.0, 1.0, 1.0, 1.0])
        call cpu_render(c, l)
        call check(all(c%rgba == below), "a wholly transparent tile leaves the pixels below unchanged")
    end subroutine check_transparent_tile

    subroutine check_opaque_by_word()
        !! Shared texels hide what is below when their owner says so, and blend
        !! with it by their A when nobody does.
        type(gfx_list_t) :: l
        type(gfx_cpu_t) :: c
        integer(c_int32_t), target :: picture(40, 40)
        integer :: t, all_of_it(4, 1)
        logical :: hides
        picture = 9 + 256 * (8 + 256 * 7)   ! R, G, B, and A is 0
        all_of_it(:, 1) = [0, 0, 40, 40]
        t = cpu_texture_create(c, 40, 40)
        call gfx_list_reset(l, 80, 100, [0.2, 0.5, 0.75, 1.0])
        call gfx_add_quad(l, [0, 0, 80, 100], t, .false., reshape([0.0, 0.0, 40.0, 0.0, 40.0, &
            40.0, 0.0, 40.0], [2, 4]), reshape([0.0, 0.0, 1.0, 0.0, 1.0, 1.0, 0.0, 1.0], [2, 4]), &
            [1.0, 1.0, 1.0, 1.0])
        call cpu_texture_share(c, t, picture, all_of_it)
        call cpu_render(c, l)
        call check(all(c%rgba(1, :, :) == 51_int8), "shared texels without A let through what is below")
        call cpu_texture_share(c, t, picture, all_of_it, .true.)
        call cpu_render(c, l)
        hides = all(c%rgba(1, 1:40, 1:40) == 9_int8) .and. all(c%rgba(3, 1:40, 1:40) == 7_int8)
        call check(hides .and. c%rgba(1, 41, 40) == 51_int8 .and. c%rgba(1, 40, 41) == 51_int8, &
            "and hide it by the word of their owner")
    end subroutine check_opaque_by_word

    subroutine check_band_seams()
        !! Frames are drawn in bands of rows. Moving the content down by 13 rows
        !! puts other rows at the band edges and must only move the pixels.
        type(gfx_list_t) :: a, b
        type(gfx_cpu_t) :: ca, cb
        integer :: ta, tb
        ta = cpu_texture_create(ca, 4, 4)
        call cpu_texture_update(ca, ta, 0, 0, tex)
        tb = cpu_texture_create(cb, 4, 4)
        call cpu_texture_update(cb, tb, 0, 0, tex)
        call seams(a, ta, 0)
        call seams(b, tb, 13)
        call cpu_render(ca, a)
        call cpu_render(cb, b)
        call check(all(ca%rgba(:, :, 1:100) == cb%rgba(:, :, 14:113)), &
            "drawing in bands only moves pixels with the content")
    end subroutine check_band_seams

    subroutine seams(l, texture, dy)
        type(gfx_list_t), intent(inout) :: l
        integer, intent(in) :: texture, dy
        real :: y
        y = real(dy)
        call gfx_list_reset(l, 64, 100 + dy, [0.75, 0.75, 0.75, 1.0])
        call gfx_add_shape(l, [0, 0, 64, 100 + dy], [4.0, 20.0 + y, 40.0, 50.0], &
            [1.0, 1.0, 1.0, 0.6], [0.1, 0.4, 0.8, 1.0], [6.0, 2.0, 0.0, 0.0])
        call gfx_add_quad(l, [0, 0, 64, 100 + dy], texture, .true., reshape([20.0, 25.0 + y, &
            60.0, 25.0 + y, 60.0, 90.0 + y, 20.0, 90.0 + y], [2, 4]), &
            reshape([0.0, 0.0, 1.0, 0.0, 1.0, 1.0, 0.0, 1.0], [2, 4]), [1.0, 1.0, 1.0, 0.8])
    end subroutine seams

    subroutine check_cpu_pixels()
        ! Background, a plain fill, the border of the rounded box, the checker.
        integer :: c(3)
        call check(all(rgb(cpu%rgba, 2, 2) == [191, 191, 191]), "clear colour")
        call check(all(rgb(cpu%rgba, 10, 10) == [0, 0, 128]), "plain rectangle")
        call check(all(rgb(cpu%rgba, 60, 4) == [26, 102, 204]), "border of the rounded box")
        call check(all(rgb(cpu%rgba, 60, 15) == [255, 255, 255]), "inside of the rounded box")
        c = rgb(cpu%rgba, 41, 5)
        call check(c(1) > 26 .and. c(1) < 191, "antialiased rounded corner")
        call check(all(rgb(cpu%rgba, 130, 4) == [255, 255, 255]) .and. &
            all(rgb(cpu%rgba, 131, 4) == [0, 0, 0]), "checker pattern")
        c = rgb(cpu%rgba, 12, 82)
        call check(all(c == [255, 0, 0]) .or. all(c == [96, 96, 223]), "nearest texel colours")
        call check(all(rgb(cpu%rgba, 4, 40) == [191, 191, 191]), "clip keeps the line inside")
    end subroutine check_cpu_pixels

    function rgb(px, x, y) result(c)
        integer(int8), intent(in) :: px(:, :, :)
        integer, intent(in) :: x, y
        integer :: c(3)
        c = u8(px(1:3, x + 1, y + 1))
    end function rgb

    elemental integer function u8(b)
        integer(int8), intent(in) :: b
        u8 = iand(int(b), 255)
    end function u8

end program test_render
