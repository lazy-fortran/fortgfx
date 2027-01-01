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
    type(gfx_list_t) :: list, flat ! the same pictures in pieces and one by one
    real :: at(4, ITEMS), tone(4, ITEMS), corner(ITEMS), r(12), swap(4)
    integer :: clip(4, ITEMS), n, k, m, first, state(64), wrong, id
    logical :: is_picture(ITEMS)
    integer :: piece(ITEMS) = 0
    real :: row_now(11, ITEMS) = -1.0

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
        call build(list, .true.)
        call build(flat, .false.)
        call compare()
    end do
    call check_work()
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

    subroutine build(target, folded)
        type(gfx_list_t), intent(inout) :: target
        logical, intent(in) :: folded
        integer :: k
        real :: x, y
        call gfx_list_reset(target, W, H, [0.1, 0.2, 0.3, 1.0])
        do k = first, ITEMS
            if (is_picture(k) .and. mod(k, 2) == 1) then
                call add_row(target, k, folded, SIZE_T)
                cycle
            end if
            if (is_picture(k)) then
                x = anint(at(1, k))
                y = anint(at(2, k))
                call gfx_add_quad(target, clip(:, k), id, .false., reshape([x, y, x + SIZE_T, y, x + SIZE_T, &
                    y + SIZE_T, x, y + SIZE_T], [2, 4]), reshape([0.0, 0.0, 1.0, 0.0, 1.0, 1.0, 0.0, 1.0], [2, 4]), &
                    merge([1.0, 1.0, 1.0, 1.0], tone(:, k), corner(k) <= 0.0))
                cycle
            end if
            call gfx_add_shape(target, clip(:, k), at(:, k), tone(:, k), [1.0, 1.0, 1.0, 1.0], &
                [corner(k), merge(1.0, 0.0, corner(k) > 6.0), 0.0, 0.0])
        end do
    end subroutine build

    subroutine add_row(target, k, folded, side)
        !! A row of letters and a larger picture at item k: one piece that stays
        !! as long as they do, or the same pictures one by one.
        type(gfx_list_t), intent(inout) :: target
        integer, intent(in) :: k, side
        logical, intent(in) :: folded
        real :: now(11), box(4), uv(4), x
        integer :: j, s
        now = [at(:, k), tone(:, k), corner(k), real(id), real(side)]
        if (folded) then
            if (piece(k) == 0) piece(k) = gfx_piece_new(target)
            if (all(row_now(:, k) == now)) then
                call gfx_add_piece(target, clip(:, k), piece(k))
                return
            end if
            row_now(:, k) = now
            call gfx_piece_clear(target, piece(k))
        end if
        x = anint(at(1, k))
        do j = 1, 7
            s = merge(50, 11, j == 4)
            box = [x, anint(at(2, k)), x + s, anint(at(2, k)) + s]
            uv = [real(3 * j), 30.0, real(3 * j + s), 30.0 + s] / side
            x = x + s - 2
            if (folded) then
                call gfx_piece_picture(target, piece(k), id, box, uv, tone(:, k))
            else
                call gfx_add_quad(target, clip(:, k), id, .false., reshape([box(1:2), box(3), box(2), box(3:4), &
                    box(1), box(4)], [2, 4]), reshape([uv(1:2), uv(3), uv(2), uv(3:4), uv(1), uv(4)], [2, 4]), tone(:, k))
            end if
        end do
        if (folded) call gfx_add_piece(target, clip(:, k), piece(k))
    end subroutine add_row

    subroutine check_work()
        !! What nobody sees or what stays as it is takes no time, so it must not count as work.
        integer, parameter :: SIDE = 512
        type(gfx_cpu_t) :: r
        type(gfx_list_t) :: l
        integer(int8) :: window(4, SIDE, SIDE)
        real :: open_work, covered_work, right_work
        integer :: t, n
        window = -1_int8
        t = cpu_texture_create(r, SIDE, SIDE)
        call cpu_texture_update(r, t, 0, 0, window)
        do n = 1, 4
            call gfx_list_reset(l, SIDE, SIDE, [0.0, 0.0, 0.0, 1.0])
            do k = 1, 20 ! large discs, from frame 3 on only in the left half
                call gfx_add_shape(l, [0, 0, merge(SIDE, SIDE / 2, n < 3), SIDE], [0.5 * SIDE, 0.5 * SIDE, 0.5 * SIDE, 0.0], &
                    [0.5, 0.05 * k, 0.5, 0.5], [1.0, 1.0, 1.0, 1.0], [0.0, 0.0, 2.0, 0.0])
            end do
            if (n == 2) call gfx_add_quad(l, [0, 0, SIDE, SIDE], t, .false., reshape([0, 0, SIDE, 0, SIDE, SIDE, 0, SIDE] * 1.0, &
                [2, 4]), reshape([0.0, 0.0, 1.0, 0.0, 1.0, 1.0, 0.0, 1.0], [2, 4]), [1.0, 1.0, 1.0, 1.0])
            if (n > 2) call gfx_add_shape(l, [0, 0, SIDE, SIDE], [SIDE - 20.0, 10.0, 10.0, 10.0], [0.2 * n, 0.0, 0.0, 1.0], &
                [0.0, 0.0, 0.0, 0.0], [0.0, 0.0, 0.0, 0.0])
            call cpu_render(r, l)
            if (n == 1) open_work = cpu_work(r)
            if (n == 2) covered_work = cpu_work(r)
            if (n == 4) right_work = cpu_work(r)
        end do
        if (covered_work > 0.05 * open_work) call fail("what is covered counts as work")
        if (right_work > 0.05 * open_work) call fail("what stays counts as work")
    end subroutine check_work

    subroutine fail(what)
        character(len=*), intent(in) :: what
        print "(a)", "FAIL: " // what
        error stop 1
    end subroutine fail

    subroutine compare()
        type(gfx_cpu_t) :: fresh
        integer :: id
        id = cpu_texture_create(fresh, SIZE_T, SIZE_T)
        call cpu_texture_update(fresh, id, 0, 0, texels)
        call cpu_render(kept, list)
        call cpu_render(fresh, flat)
        if (any(kept%rgba /= fresh%rgba)) wrong = wrong + 1
    end subroutine compare

end program test_changes
