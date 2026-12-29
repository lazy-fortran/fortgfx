program test_rows
    !! The loops over rows against one channel at a time with a real division,
    !! for every pair of values.
    use iso_fortran_env, only: int32, int64
    use iso_c_binding, only: c_f_pointer, c_loc
    use fortgfx_rows, only: row_fill, row_copy, row_pairs, row_texels, over, colour_pixel, tint_t
    implicit none
    integer, parameter :: N = 256
    integer(int32), target :: d(N), before(N), s(N)
    integer(int64), pointer, contiguous :: pairs(:)
    type(tint_t) :: tint
    integer :: failures, a, c, k, i, want(4), got(4), old(4), tone(4), worst
    failures = 0
    worst = 0
    call c_f_pointer(c_loc(d), pairs, [N / 2])

    ! Every alpha over every value, in all four channels.
    do a = 0, 255
        tone = [a, a / 2, 0, a]
        do i = 1, N
            before(i) = pixel([i - 1, 256 - i, modulo(i * 7, 256), 255])
        end do
        d = before
        call row_pairs(N / 2, pairs, pixel(tone))
        do i = 1, N
            old = parts(before(i))
            do k = 1, 4
                want(k) = tone(k) + nint(old(k) * (255 - a) / 255.0)
            end do
            if (any(parts(d(i)) /= want)) failures = failures + 1
            if (d(i) /= over(pixel(tone), before(i))) failures = failures + 1
        end do
    end do
    call report("a colour over a row")

    ! Letters, pictures and tinted pictures: coverage in the texel's alpha.
    do c = 1, 4
        select case (c)
        case (1)
            tint%straight = [200, 30, 0, 255]
        case (2)
            tint%straight = [200, 30, 0, 100]
        case (3)
            tint%straight = [255, 255, 255, 255]
        case (4)
            tint%straight = [255, 255, 255, 77]
        end select
        tint%plain = all(tint%straight(1:3) == 255)
        tint%premultiplied = colour_pixel([tint%straight(1:3) * tint%straight(4) / 65025.0, &
            tint%straight(4) / 255.0])
        do a = 0, 255
            do i = 1, N
                before(i) = pixel([modulo(i * 31, 256), i - 1, 255, 255])
                if (mod(i, 2) == 0) then
                    s(i) = pixel([255, 255, 255, a])
                else
                    s(i) = pixel([i - 1, modulo(i * 13, 256), 256 - i, a])
                end if
            end do
            d = before
            call row_texels(N, d, s, tint)
            do i = 1, N
                got = parts(d(i))
                old = parts(before(i))
                tone = parts(s(i))
                do k = 1, 4
                    worst = max(worst, abs(got(k) - nint(blended(tone, tint%straight, old, k))))
                end do
            end do
        end do
    end do
    ! Rounded: texel times tint, times alpha, alpha itself and the pixel below, at most half a level each.
    if (worst > 2) failures = failures + 1
    print "(a,i2,a)", "largest difference of a texel: ", worst, " of 255"
    call report("texels over a row")

    call row_fill(N, d, before(3))
    if (any(d /= before(3))) failures = failures + 1
    call row_copy(N, d, before)
    if (any(d /= before)) failures = failures + 1
    if (any(parts(colour_pixel([0.0, 0.5, 1.0, 2.0])) /= [0, 128, 255, 255])) failures = failures + 1
    call report("fill, copy and colour")
    if (failures > 0) error stop 1

contains

    pure real function blended(texel, tone, below, k) result(v)
        !! Straight texel times straight tint over a pixel, without rounding.
        integer, intent(in) :: texel(4), tone(4), below(4), k
        real :: alpha
        alpha = texel(4) * tone(4) / 65025.0
        v = below(k) * (1.0 - alpha)
        if (k == 4) v = v + 255.0 * alpha
        if (k < 4) v = v + texel(k) * tone(k) / 255.0 * alpha
    end function blended

    pure integer(int32) function pixel(c) result(p)
        integer, intent(in) :: c(4)
        p = ior(ior(c(1), ishft(c(2), 8)), ior(ishft(c(3), 16), ishft(c(4), 24)))
    end function pixel

    pure function parts(p) result(c)
        integer(int32), intent(in) :: p
        integer :: c(4), j
        do j = 1, 4
            c(j) = iand(ishft(p, 8 - 8 * j), 255)
        end do
    end function parts

    subroutine report(what)
        character(len=*), intent(in) :: what
        print "(a,a)", merge("ok      ", "FAILED  ", failures == 0), what
    end subroutine report
end program test_rows
