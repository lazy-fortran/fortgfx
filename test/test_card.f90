program test_card
    !! A frame that processor and GPU paint in turn equals, within rounding,
    !! the one that the processor alone paints anew. From one picture to the
    !! next items, texels, layers and sizes change.
    use iso_c_binding, only: c_float, c_loc
    use iso_fortran_env, only: int8
    use fortgfx_list
    use fortgfx_cpu
    use fortgfx_card
    implicit none
    integer, parameter :: ITEMS = 12, PICTURES = 400
    ! As in test_render: largest difference, and share of pixels above 2
    integer, parameter :: MAX_DIFF = 8
    real, parameter :: MAX_ROUGH = 0.01
    type(gfx_cpu_t) :: kept
    type(gfx_card_t) :: card
    type(gfx_list_t) :: list, flat ! the same pictures in pieces and one by one
    integer(int8), allocatable :: texels(:, :, :)
    integer(int8), allocatable, target :: lent(:, :, :) ! memory of somebody else for the second half of the pictures
    real :: at(4, ITEMS), tone(4, ITEMS), corner(ITEMS), r(12)
    real(c_float) :: layer(16, 3), view(12)
    integer :: clip(4, ITEMS), n, k, state(64), wrong, id, w, h, worst
    logical :: is_picture(ITEMS)
    integer :: piece(ITEMS) = 0
    real :: row_now(11, ITEMS) = -1.0
    character(len=8) :: need

    state = 4712
    call random_seed(put=state)
    w = 203
    h = 151
    if (.not. card_open(card, w, h)) then
        call get_environment_variable("FORTGFX_REQUIRE_GPU", need)
        if (len_trim(need) > 0) error stop "a GPU is required (FORTGFX_REQUIRE_GPU)"
        print "(a)", "no Vulkan device: the processor paints all pictures"
    end if
    call check_later()
    wrong = 0
    worst = 0
    id = 0
    call new_texture(100)
    layer(:, 1) = real([10, 10, 30, 20, 1, 0, 0, 1, 0, 0, 1, 1, 0, 2, 1, 0], c_float)
    layer(:, 2) = real([20.0, 5.0, 6.0, 0.0, 0.0, 0.5, 0.0, 1.0, 0.0, 0.5, 0.0, 1.0, 0.0, 0.0, 2.0, 0.0], c_float)
    layer(:, 3) = real([5.0, 25.0, 4.0, 0.0, 0.9, 0.5, 0.1, 0.8, 0.9, 0.5, 0.1, 0.8, 0.0, 0.0, 2.0, 0.0], c_float)
    call cpu_layer_set(kept, 1, layer, 3)
    view = 0
    view(5:7) = [2.0, 30.0, 20.0]
    view(10) = 2.0
    do k = 1, ITEMS
        call new_item(k)
    end do
    do n = 1, PICTURES
        call random_number(r)
        k = 1 + int(r(1) * ITEMS)
        select case (int(r(2) * 9))
        case (0, 1)
            call new_item(k)
        case (2)
            tone(:, k) = [r(3:5), merge(1.0, r(6), r(7) > 0.5)]
        case (3)
            at(1:2, k) = at(1:2, k) + nint(6.0 * r(3:4) - 3.0)
        case (4)
            view(6:7) = view(6:7) + nint(4.0 * r(3:4) - 2.0)
        case (5) ! a few texels
            k = 1 + int(r(3) * (size(texels, 2) - 3))
            texels(1, k:k + 3, 40) = texels(1, k:k + 3, 40) + 9_int8
            call cpu_texture_update(kept, id, k - 1, 39, texels(:, k:k + 3, 40:40))
        case (6)
            layer(6, 2) = r(3)
            call cpu_layer_set(kept, 1, layer, 3)
        case (7)
            if (r(3) > 0.5) call new_texture(60 + int(r(4) * 60.0))
        case (8)
            if (r(3) < 0.3) w = 150 + int(r(4) * 100.0)
            if (r(3) < 0.3) h = 120 + int(r(5) * 100.0)
        end select
        card%least_gain = merge(0.0, huge(1.0), r(12) > 0.5)
        call build(list, .true.)
        call build(flat, .false.)
        call compare()
    end do
    print "(i0, a, i0, a, i0)", PICTURES, " pictures, by the GPU ", card%frames, ", largest difference ", worst
    if (card%active .and. card%frames < PICTURES / 4) error stop "the GPU painted too few"
    call card_close(card)
    if (wrong > 0) then
        print "(i0, a)", wrong, " pictures differ from those painted anew"
        error stop 1
    end if

contains

    subroutine check_later()
        !! The GPU is opened with the third large frame and keeps the picture.
        type(gfx_card_t) :: later
        type(gfx_cpu_t) :: cpu
        type(gfx_list_t) :: one
        integer :: k
        call card_open_later(later) ! the loader of the system has set the functions by now
        later%least_gain = 0.0
        do k = 1, 4
            call gfx_list_reset(one, 64, 64, [0.0, 0.0, 0.0, 1.0])
            ! Only the left half changes after the first frame
            call gfx_add_shape(one, [0, 0, 64, 64], [32.0, 0.0, 32.0, 64.0], [0.0, 1.0, 0.0, 1.0], [0.0, 0.0, 0.0, 0.0], &
                [0.0, 0.0, 0.0, 0.0])
            call gfx_add_shape(one, [0, 0, 64, 64], [0.0, 0.0, 32.0, 64.0], [real(k) / 5.0, 0.0, 0.0, 1.0], &
                [0.0, 0.0, 0.0, 0.0], [0.0, 0.0, 0.0, 0.0])
            call card_render(later, cpu, one)
            if (any(iand(int(later%rgba(:, 40, 10)), 255) /= [0, 255, 0, 255])) error stop "the picture was lost"
            if (abs(iand(int(later%rgba(1, 5, 10)), 255) - 51 * k) > 1) error stop "the change was not painted"
            if (k < 3 .and. (later%active .or. later%is_wanted)) error stop "the GPU came too early"
            if (k >= 3 .and. .not. later%is_wanted) error stop "large frames want no GPU"
            if (later%active .and. later%frames /= k - 2) error stop "the GPU did not paint"
        end do
        call card_close(later)
    end subroutine check_later

    subroutine new_texture(side)
        integer, intent(in) :: side
        integer :: i, j
        if (id > 0) call cpu_texture_release(kept, id)
        if (allocated(texels)) deallocate (texels)
        allocate (texels(4, side, side))
        do j = 1, side
            do i = 1, side
                texels(:, i, j) = [int(j, int8), int(i, int8), int(mod(i * j, 128), int8), -1_int8]
            end do
        end do
        id = cpu_texture_create(kept, side, side)
        call cpu_texture_update(kept, id, 0, 0, texels)
    end subroutine new_texture

    subroutine new_item(k)
        integer, intent(in) :: k
        real :: r(14)
        call random_number(r)
        is_picture(k) = r(14) > 0.7
        at(:, k) = anint([r(1) * w - 20.0, r(2) * h - 20.0, 1.0 + r(3) * 190.0, 1.0 + r(4) * 140.0])
        tone(:, k) = [r(6:8), merge(1.0, r(9), r(9) > 0.4)]
        corner(k) = merge(0.0, 9.0 * r(10), r(10) > 0.4)
        clip(:, k) = [0, 0, w, h]
        if (r(11) > 0.4) clip(:, k) = [int(r(12) * 90.0), int(r(13) * 70.0), int(r(1) * 160.0), int(r(2) * 120.0)]
    end subroutine new_item

    subroutine build(target, folded)
        type(gfx_list_t), intent(inout) :: target
        logical, intent(in) :: folded
        integer :: k
        real :: x, y, s
        call gfx_list_reset(target, w, h, [0.1, 0.2, 0.3, 1.0])
        s = real(size(texels, 2))
        do k = 1, ITEMS
            if (is_picture(k) .and. mod(k, 2) == 1) then
                call add_row(target, k, folded, size(texels, 2))
                cycle
            end if
            if (is_picture(k)) then
                x = at(1, k)
                y = at(2, k)
                call gfx_add_quad(target, clip(:, k), id, .false., reshape([x, y, x + s, y, x + s, &
                    y + s, x, y + s], [2, 4]), reshape([0.0, 0.0, 1.0, 0.0, 1.0, 1.0, 0.0, 1.0], [2, 4]), &
                    merge([1.0, 1.0, 1.0, 1.0], tone(:, k), corner(k) <= 0.0))
                cycle
            end if
            call gfx_add_shape(target, clip(:, k), at(:, k), tone(:, k), [1.0, 1.0, 1.0, 1.0], &
                [corner(k), merge(1.0, 0.0, corner(k) > 6.0), 0.0, 0.0])
            if (k == ITEMS / 2) call gfx_add_layer(target, [0, 0, w, h], 1, 3, view)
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

    subroutine compare()
        type(gfx_cpu_t) :: fresh
        integer :: other, diff(4, w, h)
        logical :: is_new
        integer :: row
        integer(int8), pointer, contiguous :: pixels(:, :, :)
        other = cpu_texture_create(fresh, size(texels, 2), size(texels, 3))
        do while (other /= id)
            other = cpu_texture_create(fresh, size(texels, 2), size(texels, 3))
        end do
        call cpu_texture_update(fresh, other, 0, 0, texels)
        call cpu_layer_set(fresh, 1, layer, 3)
        call cpu_render(fresh, flat)
        if (n <= PICTURES / 2) then
            call card_render(card, kept, list)
            diff = abs(iand(int(card%rgba), 255) - iand(int(fresh%rgba), 255))
        else
            is_new = .not. allocated(lent)
            if (.not. is_new) is_new = size(lent, 2) /= w .or. size(lent, 3) /= h
            if (is_new .and. allocated(lent)) deallocate (lent)
            if (is_new) allocate (lent(4, w, h), source=85_int8)
            call cpu_find_changes(kept, list, is_new)
            if (mod(n, 2) == 0) then
                call card_paint(card, kept, list, c_loc(lent))
            else if (card_paints(card, kept, list, pixels)) then
                do row = 1, kept%nareas
                    associate (a => kept%areas(:, row))
                        lent(:, a(1) + 1:a(1) + a(3), a(2) + 1:a(2) + a(4)) = pixels(:, a(1) + 1:a(1) + a(3), a(2) + 1:a(2) + a(4))
                    end associate
                end do
            else if (kept%nareas > 0) then
                do row = 1, (h - 1) / TILE + 1
                    call cpu_paint_strip(kept, list, row, pixels)
                    call take_strip(pixels, TILE * (row - 1))
                end do
            end if
            diff = abs(iand(int(lent), 255) - iand(int(fresh%rgba), 255))
        end if
        worst = max(worst, maxval(diff))
        if (maxval(diff) > MAX_DIFF .or. count(any(diff > 2, dim=1)) > MAX_ROUGH * w * h) wrong = wrong + 1
    end subroutine compare

    subroutine take_strip(pixels, above)
        integer(int8), intent(in) :: pixels(:, :, :)
        integer, intent(in) :: above
        integer :: k, x, y
        do k = 1, kept%nareas
            associate (a => kept%areas(:, k))
                do y = max(above, a(2)) + 1, min(above + TILE, a(2) + a(4))
                    do x = a(1) + 1, a(1) + a(3)
                        lent(:, x, y) = pixels(:, x, y - above)
                    end do
                end do
            end associate
        end do
    end subroutine take_strip

end program test_card
