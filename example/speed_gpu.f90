program speed_gpu
    !! Milliseconds of the graphics card for one picture of 1920 x 1080 with the
    !! scenes of speed.f90, mean of 200 pictures after 20 others. Each picture is
    !! also copied to main memory, as a program without a window gets it.
    use iso_fortran_env, only: int8, int64
    use fortgfx_list
    use fortgfx_gpu
    implicit none
    integer, parameter :: W = 1920, H = 1080, ALL(4) = [0, 0, W, H], CASES = 10
    character(len=*), parameter :: NAMES(CASES) = [character(len=36) :: "opaque area", "translucent area", &
        "rounded rectangle", "opaque picture", "translucent picture", "picture scaled smoothly", &
        "10,000 letters", "1,000 visible shapes", "1,000 shapes below an opaque one", "one small change in 1,000 shapes"]
    type(gfx_gpu_t) :: r
    type(gfx_list_t) :: list
    integer(int8), allocatable :: texels(:, :, :)
    integer :: c, i, opaque, clear, letters
    integer(int64) :: t0, t1, rate
    real :: best
    integer(int8), allocatable :: seen(:, :, :)

    if (.not. gpu_open_offscreen(r, W, H)) error stop "no graphics card"
    print "(a)", gpu_device_name(r)
    allocate (texels(4, W, H))
    do i = 1, W
        texels(1:3, i, :) = int(mod(i, 100), int8)
    end do
    texels(4, :, :) = -1_int8
    opaque = picture(texels)
    texels(4, :, :) = 100_int8
    clear = picture(texels)
    texels(1:3, :, :) = -1_int8
    do i = 1, W
        texels(4, i, :) = merge(-1_int8, int(mod(i, 3) * 60, int8), mod(i, 8) == 3)
        if (mod(i, 8) > 4 .or. mod(i, 8) == 1) texels(4, i, :) = 0_int8
    end do
    letters = picture(texels(:, 1:256, 1:256))
    call system_clock(count_rate=rate)
    do c = 1, CASES
        do i = 1, 220
            call scene(c, real(mod(i, 5)))
            if (i == 21) call gpu_read(r, seen)
            if (i == 21) call system_clock(t0)
            if (.not. gpu_render(r, list)) error stop "a picture was not drawn"
        end do
        call system_clock(t1)
        best = 1000.0 * real(t1 - t0) / real(rate) / 200
        call gpu_read(r, seen)
        print "(a, f9.3, i12)", NAMES(c), best, sum(iand(int(seen), 255) / 1)
    end do
    call gpu_close(r)

contains

    integer function picture(t) result(id)
        integer(int8), intent(in), contiguous :: t(:, :, :)
        id = gpu_texture_create(r, size(t, 2), size(t, 3))
        call gpu_texture_update(r, id, 0, 0, t)
    end function picture

    subroutine scene(c, i)
        integer, intent(in) :: c
        real, intent(in) :: i
        real :: whole(4), tone(4)
        integer :: k
        whole = [0.0, 0.0, real(W), real(H)]
        tone = [0.3, i / 10.0, 0.5, 1.0]
        call gfx_list_reset(list, W, H, [i / 10.0, 0.1, 0.1, 1.0])
        select case (c)
        case (1)
            call gfx_add_shape(list, ALL, whole, tone, tone, [0.0, 0.0, 0.0, 0.0])
        case (2)
            call gfx_add_shape(list, ALL, whole, [tone(1:3), 0.4], tone, [0.0, 0.0, 0.0, 0.0])
        case (3)
            call gfx_add_shape(list, ALL, whole, tone, [1.0, 1.0, 1.0, 1.0], [12.0, 1.0, 0.0, 0.0])
        case (4)
            call quad(opaque, .false., whole + [i, 0.0, 0.0, 0.0], 1.0, [1.0, 1.0, 1.0, 1.0])
        case (5)
            call quad(clear, .false., whole, 1.0, [1.0, 1.0, 1.0, 1.0])
        case (6)
            call quad(opaque, .true., whole + [i, 0.0, 0.0, 0.0], 0.7, [1.0, 1.0, 1.0, 1.0])
        case (7)
            do k = 0, 9999
                call quad(letters, .false., [real(mod(k, 200) * 9), real(k / 200 * 18), 8.0, 16.0], 0.0, tone)
            end do
        case (8, 9, 10)
            if (c == 10) then
                list%clear = [0.1, 0.1, 0.1, 1.0]
                tone(2) = 0.5
            end if
            do k = 0, 999
                call gfx_add_shape(list, ALL, [real(mod(k, 40) * 48), real(k / 40 * 43), 90.0, 70.0], &
                    [tone(1), mod(k, 9) / 9.0, merge(0.5, i / 10.0, c == 10), 0.8], tone, [6.0, 1.0, 0.0, 0.0])
            end do
            if (c == 9) call gfx_add_shape(list, ALL, whole, [0.5, 0.5, 0.5, 1.0], tone, [0.0, 0.0, 0.0, 0.0])
            if (c == 10) call gfx_add_shape(list, ALL, [700.0 + i, 500.0, 2.0, 18.0], tone, tone, [0.0, 0.0, 0.0, 0.0])
        end select
    end subroutine scene

    subroutine quad(id, linear, at, part, tone)
        !! part of the texture, 0: one texel for each pixel.
        integer, intent(in) :: id
        logical, intent(in) :: linear
        real, intent(in) :: at(4), part, tone(4)
        real :: u(2)
        u = part
        if (part <= 0.0) u = at(3:4) / 256.0
        call gfx_add_quad(list, ALL, id, linear, reshape([at(1), at(2), at(1) + at(3), at(2), &
            at(1) + at(3), at(2) + at(4), at(1), at(2) + at(4)], [2, 4]), &
            reshape([0.0, 0.0, u(1), 0.0, u(1), u(2), 0.0, u(2)], [2, 4]), tone)
    end subroutine quad

end program speed_gpu
