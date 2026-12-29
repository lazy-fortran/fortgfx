module fortgfx_rows
    !! Rows of pixels painted with whole numbers: all drawing on the processor
    !! ends in these loops. A pixel is one 32-bit number, red lowest.
    !!
    !! Two channels stand in one number, 16 bits apart, so that one product
    !! serves both. x / 255 is rounded exactly: with t = x + 128 it is
    !! (t + t / 256) / 256 for all x up to 255 * 255. Translucent sources are
    !! premultiplied, so no sum of two channels exceeds 255.
    use iso_fortran_env, only: int8, int32, int64
    implicit none
    private
    public :: row_fill, row_pairs, row_texels, row_copy, over, mixed, colour_pixel, tint_t

    integer(int64), parameter :: LOW = int(z'00FF00FF', int64), HALF = int(z'00800080', int64)
    integer(int64), parameter :: LOW4 = int(z'00FF00FF00FF00FF', int64)
    integer(int64), parameter :: HALF4 = int(z'0080008000800080', int64)
    integer(int32), parameter :: WHITE = int(z'00FFFFFF', int32)
    integer(int32), parameter :: OPAQUE = not(WHITE)

    type :: tint_t
        !! A colour that multiplies texels.
        integer :: straight(4) = 255 ! red, green, blue, alpha
        integer(int32) :: premultiplied = -1_int32
        logical :: plain = .true.   ! red, green and blue change nothing
    end type tint_t

contains

    pure integer(int32) function colour_pixel(c) result(p)
        !! Four values 0..1 as a pixel, rounded to nearest.
        real, intent(in) :: c(4)
        integer :: k
        p = 0
        do k = 4, 1, -1
            p = ior(ishft(p, 8), int(max(0.0, min(1.0, c(k))) * 255.0 + 0.5, int32))
        end do
    end function colour_pixel

    pure integer(int32) function over(s, d) result(p)
        !! A premultiplied pixel s over d.
        integer(int32), intent(in) :: s, d
        integer(int64) :: k, a, b
        k = 255 - iand(ishft(s, -24), 255)
        a = iand(int(d, int64), LOW) * k + HALF
        b = iand(ishft(int(d, int64), -8), LOW) * k + HALF
        a = iand(ishft(a + iand(ishft(a, -8), LOW), -8), LOW) + iand(int(s, int64), LOW)
        b = iand(ishft(b + iand(ishft(b, -8), LOW), -8), LOW) + iand(ishft(int(s, int64), -8), LOW)
        p = ior(int(a, int32), ishft(int(b, int32), 8))
    end function over

    pure integer(int32) function mixed(inside, border, inner, outer) result(p)
        !! Two premultiplied colours, the first with the coverage inner, the
        !! second with outer - inner, of 255.
        integer(int32), intent(in) :: inside, border
        integer, intent(in) :: inner, outer
        integer(int64) :: a, b, k, m
        k = inner
        m = outer - inner
        a = iand(int(inside, int64), LOW) * k + iand(int(border, int64), LOW) * m + HALF
        b = iand(ishft(int(inside, int64), -8), LOW) * k + iand(ishft(int(border, int64), -8), LOW) * m + HALF
        a = iand(ishft(a + iand(ishft(a, -8), LOW), -8), LOW)
        b = iand(ishft(b + iand(ishft(b, -8), LOW), -8), LOW)
        p = ior(int(a, int32), ishft(int(b, int32), 8))
    end function mixed

    pure subroutine row_fill(n, d, c)
        integer, intent(in) :: n
        integer(int32), intent(out) :: d(n)
        integer(int32), intent(in) :: c
        integer :: i
        do i = 1, n
            d(i) = c
        end do
    end subroutine row_fill

    pure subroutine row_copy(n, d, s)
        integer, intent(in) :: n
        integer(int32), intent(out) :: d(n)
        integer(int32), intent(in) :: s(n)
        d = s
    end subroutine row_copy


    pure subroutine row_pairs(n, d, c)
        !! One premultiplied colour over n pairs of pixels, two in each number. The factor is
        !! halved and the product doubled by a shift, so that it never reaches
        !! the sign.
        integer, intent(in) :: n
        integer(int64), intent(inout) :: d(n)
        integer(int32), intent(in) :: c
        integer(int64) :: a, b, s, k, odd
        integer :: i
        s = iand(int(c, int64), int(z'FFFFFFFF', int64))
        s = ior(s, ishft(s, 32))
        k = 255 - iand(ishft(c, -24), 255)
        odd = -iand(k, 1_int64)
        k = k / 2
        do i = 1, n
            a = iand(d(i), LOW4)
            b = iand(ishft(d(i), -8), LOW4)
            a = ishft(a * k, 1) + iand(a, odd) + HALF4
            b = ishft(b * k, 1) + iand(b, odd) + HALF4
            a = a + iand(ishft(a, -8), LOW4)
            b = b + iand(ishft(b, -8), LOW4)
            d(i) = ior(iand(ishft(a, -8), LOW4), iand(b, not(LOW4))) + s
        end do
    end subroutine row_pairs

    pure subroutine row_texels(n, d, s, tint)
        !! Texels with straight colour, times the tint, over the pixels. A white
        !! texel is the coverage of a letter and takes the colour of the tint.
        !! Nothing depends on a pixel but its value, so that all are done the
        !! same way, several at once.
        integer, intent(in) :: n
        integer(int32), intent(inout) :: d(n)
        integer(int32), intent(in) :: s(n)
        type(tint_t), intent(in) :: tint
        integer(int32) :: colour, common
        integer :: i, alpha
        colour = tint%premultiplied
        alpha = tint%straight(4)
        if (tint%plain) then
            do i = 1, n
                d(i) = over(times(ior(s(i), OPAQUE), share(alpha_of(s(i)) * alpha)), d(i))
            end do
            return
        end if
        common = WHITE
        do i = 1, n
            common = iand(common, s(i))
        end do
        if (common == WHITE) then
            do i = 1, n
                d(i) = over(times(colour, alpha_of(s(i))), d(i))
            end do
        else
            do i = 1, n
                d(i) = over(merge(times(colour, alpha_of(s(i))), tinted(s(i), tint), iand(s(i), WHITE) == WHITE), d(i))
            end do
        end if
    end subroutine row_texels

    pure integer function alpha_of(p)
        integer(int32), intent(in) :: p
        alpha_of = iand(ishft(p, -24), 255)
    end function alpha_of

    pure integer(int32) function times(colour, k) result(p)
        !! Each channel times k / 255, rounded.
        integer(int32), intent(in) :: colour
        integer, intent(in) :: k
        integer(int64) :: a, b
        a = iand(int(colour, int64), LOW) * k + HALF
        b = iand(ishft(int(colour, int64), -8), LOW) * k + HALF
        a = iand(ishft(a + iand(ishft(a, -8), LOW), -8), LOW)
        b = iand(ishft(b + iand(ishft(b, -8), LOW), -8), LOW)
        p = ior(int(a, int32), ishft(int(b, int32), 8))
    end function times

    pure integer(int32) function tinted(s, tint) result(p)
        !! Texel times tint, each channel by its own factor, premultiplied.
        integer(int32), intent(in) :: s
        type(tint_t), intent(in) :: tint
        integer :: k, a
        a = share(iand(ishft(s, -24), 255) * tint%straight(4))
        p = a
        do k = 3, 1, -1
            p = ior(ishft(p, 8), share(share(iand(ishft(s, 8 - 8 * k), 255) * tint%straight(k)) * a))
        end do
    end function tinted

    pure integer function share(x)
        !! x / 255, rounded, for x up to 255 * 255.
        integer, intent(in) :: x
        share = ishft(x + 128 + ishft(x + 128, -8), -8)
    end function share

end module fortgfx_rows
