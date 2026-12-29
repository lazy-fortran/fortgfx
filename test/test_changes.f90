program test_changes
    !! A painter that only repaints the tiles that changed gives the same
    !! pictures as one that paints each picture anew. From one picture to the
    !! next, one of colour, place, clip, order or number of items changes.
    use iso_fortran_env, only: int8
    use fortgfx_list
    use fortgfx_cpu
    implicit none
    integer, parameter :: W = 203, H = 151, ITEMS = 12, PICTURES = 600, SIZE_T = 100
    integer(int8) :: texels(4, SIZE_T, SIZE_T)
    type(gfx_cpu_t) :: kept
    type(gfx_list_t) :: list
    real :: at(4, ITEMS), tone(4, ITEMS), corner(ITEMS), r(12), swap(4)
    integer :: clip(4, ITEMS), n, k, m, first, state(64), wrong, id
    logical :: is_picture(ITEMS)

    state = 4711
    call random_seed(put=state)
    wrong = 0
    do n = 1, SIZE_T
        do k = 1, SIZE_T
            texels(:, k, n) = [int(n, int8), int(k, int8), int(mod(k * n, 128), int8), -1_int8]
            if (k > 70 .and. n > 70) texels(4, k, n) = 90_int8
        end do
    end do
    id = cpu_texture_create(kept, SIZE_T, SIZE_T)
    call cpu_texture_update(kept, id, 0, 0, texels)
    do k = 1, ITEMS
        call new_item(k)
    end do
    do n = 1, PICTURES
        call random_number(r)
        k = 1 + int(r(1) * ITEMS)
        select case (int(r(2) * 8))
        case (0)
            call new_item(k)
        case (1)
            tone(:, k) = [r(3:5), merge(1.0, r(6), r(7) > 0.5)]
        case (2)
            at(1:2, k) = at(1:2, k) + nint(6.0 * r(3:4) - 3.0)
        case (3, 4)
            m = 1 + int(r(3) * 4) ! one edge of the clip
            clip(m, k) = clip(m, k) + nint(8.0 * r(4) - 4.0)
        case (5)
            m = 1 + int(r(3) * ITEMS)
            swap = tone(:, k)
            tone(:, k) = tone(:, m)
            tone(:, m) = swap
        case (6)
            corner(k) = 12.0 * r(3)
        case (7) ! a few texels
            m = 1 + int(r(3) * (SIZE_T - 3))
            texels(1, m:m + 3, 40) = texels(1, m:m + 3, 40) + 1_int8
            call cpu_texture_update(kept, id, m - 1, 39, texels(:, m:m + 3, 40:40))
        end select
        first = 1 + int(r(12) * 2.0)
        call build()
        call compare()
    end do
    if (wrong > 0) then
        print "(i0, a)", wrong, " pictures differ from those painted anew"
        error stop 1
    end if
    print "(i0, a)", PICTURES, " pictures as if painted anew"

contains

    subroutine new_item(k)
        integer, intent(in) :: k
        real :: r(14)
        call random_number(r)
        is_picture(k) = r(14) > 0.7
        at(:, k) = [r(1) * W - 20.0, r(2) * H - 20.0, 1.0 + r(3) * 190.0, 1.0 + r(4) * 140.0]
        if (r(5) > 0.5) at(:, k) = anint(at(:, k))
        tone(:, k) = [r(6:8), merge(1.0, r(9), r(9) > 0.4)]
        corner(k) = merge(0.0, 9.0 * r(10), r(10) > 0.4)
        clip(:, k) = [0, 0, W, H]
        if (r(11) > 0.4) clip(:, k) = [int(r(12) * 90.0), int(r(13) * 70.0), int(r(1) * 160.0), int(r(2) * 120.0)]
    end subroutine new_item

    subroutine build()
        integer :: k
        real :: x, y
        call gfx_list_reset(list, W, H, [0.1, 0.2, 0.3, 1.0])
        do k = first, ITEMS
            if (is_picture(k)) then
                x = anint(at(1, k))
                y = anint(at(2, k))
                call gfx_add_quad(list, clip(:, k), id, .false., reshape([x, y, x + SIZE_T, y, x + SIZE_T, &
                    y + SIZE_T, x, y + SIZE_T], [2, 4]), reshape([0.0, 0.0, 1.0, 0.0, 1.0, 1.0, 0.0, 1.0], [2, 4]), &
                    merge([1.0, 1.0, 1.0, 1.0], tone(:, k), corner(k) <= 0.0))
                cycle
            end if
            call gfx_add_shape(list, clip(:, k), at(:, k), tone(:, k), [1.0, 1.0, 1.0, 1.0], &
                [corner(k), merge(1.0, 0.0, corner(k) > 6.0), 0.0, 0.0])
        end do
    end subroutine build

    subroutine compare()
        type(gfx_cpu_t) :: fresh
        integer :: id
        id = cpu_texture_create(fresh, SIZE_T, SIZE_T)
        call cpu_texture_update(fresh, id, 0, 0, texels)
        call cpu_render(kept, list)
        call cpu_render(fresh, list)
        if (any(kept%rgba /= fresh%rgba)) wrong = wrong + 1
    end subroutine compare

end program test_changes
