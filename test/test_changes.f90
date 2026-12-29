program test_changes
    !! A painter that only repaints the tiles that changed gives the same
    !! pictures as one that paints each picture anew. From one picture to the
    !! next, one of colour, place, clip, order or number of items changes.
    use fortgfx_list
    use fortgfx_cpu
    implicit none
    integer, parameter :: W = 203, H = 151, ITEMS = 12, PICTURES = 600
    type(gfx_cpu_t) :: kept
    type(gfx_list_t) :: list
    real :: at(4, ITEMS), tone(4, ITEMS), corner(ITEMS), r(12), swap(4)
    integer :: clip(4, ITEMS), n, k, m, first, state(64), wrong

    state = 4711
    call random_seed(put=state)
    wrong = 0
    do k = 1, ITEMS
        call new_item(k)
    end do
    do n = 1, PICTURES
        call random_number(r)
        k = 1 + int(r(1) * ITEMS)
        select case (int(r(2) * 7))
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
        real :: r(13)
        call random_number(r)
        at(:, k) = [r(1) * W - 20.0, r(2) * H - 20.0, 1.0 + r(3) * 190.0, 1.0 + r(4) * 140.0]
        if (r(5) > 0.5) at(:, k) = anint(at(:, k))
        tone(:, k) = [r(6:8), merge(1.0, r(9), r(9) > 0.4)]
        corner(k) = merge(0.0, 9.0 * r(10), r(10) > 0.4)
        clip(:, k) = [0, 0, W, H]
        if (r(11) > 0.4) clip(:, k) = [int(r(12) * 90.0), int(r(13) * 70.0), int(r(1) * 160.0), int(r(2) * 120.0)]
    end subroutine new_item

    subroutine build()
        integer :: k
        call gfx_list_reset(list, W, H, [0.1, 0.2, 0.3, 1.0])
        do k = first, ITEMS
            call gfx_add_shape(list, clip(:, k), at(:, k), tone(:, k), [1.0, 1.0, 1.0, 1.0], &
                [corner(k), merge(1.0, 0.0, corner(k) > 6.0), 0.0, 0.0])
        end do
    end subroutine build

    subroutine compare()
        type(gfx_cpu_t) :: fresh
        call cpu_render(kept, list)
        call cpu_render(fresh, list)
        if (any(kept%rgba /= fresh%rgba)) wrong = wrong + 1
    end subroutine compare

end program test_changes
