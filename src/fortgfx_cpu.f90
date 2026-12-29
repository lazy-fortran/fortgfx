module fortgfx_cpu
    !! The frame list drawn on the CPU into RGBA8, by the rules of the GPU
    !! shaders: fragments at pixel centres (top-left rule), the same distance
    !! functions, premultiplied blending into 8-bit unsigned normalised values
    !! (rounded after each blend), nearest or bilinear sampling clamped to the
    !! edge. It is the fallback without a GPU and the reference of the GPU tests.
    !!
    !! Only what changed is painted. For each tile of the frame a sum is formed
    !! over all that touches it, in order: numbers of the shapes, corners of the
    !! pictures and versions of the texels behind them. A tile whose sum is that
    !! of the last frame keeps its pixels.
    use iso_c_binding, only: c_float, c_int32_t, c_f_pointer, c_loc
    use iso_fortran_env, only: int8, int32, int64
    use fortgfx_list
    use fortgfx_rows, only: row_fill, row_pairs, row_texels, row_copy, over, colour_pixel, tint_t
    implicit none
    private
    public :: gfx_cpu_t, cpu_render, cpu_texture_create, cpu_texture_update, &
        cpu_texture_release, cpu_layer_set, cpu_layer_release

    type :: cpu_texture_t
        integer :: width = 0, height = 0
        integer(int8), allocatable :: rgba(:, :, :)
        integer(int64), allocatable :: version(:, :) ! of each tile of texels
        logical, allocatable :: opaque(:, :)         ! the same tiles
        integer(int64) :: newest = 0
    end type cpu_texture_t

    type :: cpu_layer_t
        integer :: count = 0
        integer(int64) :: version = 0
        real(c_float), allocatable :: shapes(:, :)
    end type cpu_layer_t

    type :: gfx_cpu_t
        integer :: width = 0, height = 0
        integer(int8), allocatable :: rgba(:, :, :) ! (4, width, height), the frame
        type(cpu_texture_t), allocatable :: textures(:)
        type(cpu_layer_t), allocatable :: layers(:)
        !! What the last cpu_render changed: x, y, width, height of each part.
        integer :: nareas = 0
        integer, allocatable :: areas(:, :)
        integer(int64), allocatable, private :: sums(:, :)
        integer(int64), private :: changes = 0 ! of textures and layers, never the same number twice
    end type gfx_cpu_t

    ! Pixels of a tile in both directions. Each row of tiles is drawn by one
    ! thread, all batches in order.
    integer, parameter :: TILE = 32
    ! Keeps computed ends of a run clear of rounding, in pixels.
    real, parameter :: ROUNDING = 1.0 / 64.0

contains

    ! --- resources ----------------------------------------------------------------

    integer function cpu_texture_create(r, width, height) result(id)
        type(gfx_cpu_t), intent(inout) :: r
        integer, intent(in) :: width, height
        type(cpu_texture_t), allocatable :: grown(:)
        integer :: k
        if (.not. allocated(r%textures)) allocate (r%textures(16))
        id = 0
        do k = 1, size(r%textures)
            if (r%textures(k)%width == 0) then
                id = k
                exit
            end if
        end do
        if (id == 0) then
            id = size(r%textures) + 1
            allocate (grown(2 * size(r%textures)))
            grown(1:size(r%textures)) = r%textures
            call move_alloc(grown, r%textures)
        end if
        r%textures(id)%width = max(1, width)
        r%textures(id)%height = max(1, height)
        allocate (r%textures(id)%rgba(4, r%textures(id)%width, r%textures(id)%height))
        r%textures(id)%rgba = 0
        r%changes = r%changes + 1
        r%textures(id)%newest = r%changes
        allocate (r%textures(id)%version((r%textures(id)%width - 1) / TILE + 1, &
            (r%textures(id)%height - 1) / TILE + 1), source=r%changes)
        allocate (r%textures(id)%opaque(size(r%textures(id)%version, 1), &
            size(r%textures(id)%version, 2)), source=.false.)
    end function cpu_texture_create

    subroutine cpu_texture_update(r, id, x, y, rgba)
        !! Straight RGBA at (x, y) (from 0) of a texture. A picture that comes
        !! again with few changes gets a new version only where it differs.
        type(gfx_cpu_t), intent(inout), target :: r
        integer, intent(in) :: id, x, y
        integer(int8), intent(in), contiguous, target :: rgba(:, :, :)
        integer(c_int32_t), pointer, contiguous :: old(:, :), new(:, :) ! a texel as one number
        logical :: changed(size(rgba, 2) / TILE + 2)
        integer :: tx, ty, x0, x1, y0, y1, row
        if (size(rgba, 2) == 0 .or. size(rgba, 3) == 0) return
        r%changes = r%changes + 1
        associate (t => r%textures(id))
            call c_f_pointer(c_loc(t%rgba), old, [t%width, t%height])
            call c_f_pointer(c_loc(rgba), new, [size(rgba, 2), size(rgba, 3)])
            do ty = y / TILE, (y + size(rgba, 3) - 1) / TILE
                y0 = max(y, ty * TILE)
                y1 = min(y + size(rgba, 3), (ty + 1) * TILE) - 1
                changed = .false.
                do row = y0, y1
                    do tx = x / TILE, (x + size(rgba, 2) - 1) / TILE
                        x0 = max(x, tx * TILE)
                        x1 = min(x + size(rgba, 2), (tx + 1) * TILE) - 1
                        if (is_same(x1 - x0 + 1, old(x0 + 1:x1 + 1, row + 1), &
                            new(x0 - x + 1:x1 - x + 1, row - y + 1))) cycle
                        old(x0 + 1:x1 + 1, row + 1) = new(x0 - x + 1:x1 - x + 1, row - y + 1)
                        changed(tx - x / TILE + 1) = .true.
                    end do
                end do
                do tx = x / TILE, (x + size(rgba, 2) - 1) / TILE
                    if (.not. changed(tx - x / TILE + 1)) cycle
                    t%version(tx + 1, ty + 1) = r%changes
                    t%newest = r%changes
                    t%opaque(tx + 1, ty + 1) = all(t%rgba(4, tx * TILE + 1:min(t%width, (tx + 1) * TILE), &
                        ty * TILE + 1:min(t%height, (ty + 1) * TILE)) == -1_int8)
                end do
            end do
        end associate
    end subroutine cpu_texture_update

    pure logical function is_same(n, a, b)
        integer, intent(in) :: n
        integer(c_int32_t), intent(in) :: a(n), b(n)
        integer :: k
        is_same = .false.
        do k = 1, n
            if (a(k) /= b(k)) return
        end do
        is_same = .true.
    end function is_same

    subroutine cpu_texture_release(r, id)
        type(gfx_cpu_t), intent(inout) :: r
        integer, intent(in) :: id
        if (id < 1 .or. id > size(r%textures)) return
        r%textures(id)%width = 0
        r%textures(id)%height = 0
        if (allocated(r%textures(id)%rgba)) deallocate (r%textures(id)%rgba, &
            r%textures(id)%version, r%textures(id)%opaque)
    end subroutine cpu_texture_release

    subroutine cpu_layer_set(r, id, shapes, count)
        type(gfx_cpu_t), intent(inout) :: r
        integer, intent(in) :: id, count
        real(c_float), intent(in) :: shapes(:, :)
        type(cpu_layer_t), allocatable :: grown(:)
        if (.not. allocated(r%layers)) allocate (r%layers(16))
        if (id > size(r%layers)) then
            allocate (grown(max(id, 2 * size(r%layers))))
            grown(1:size(r%layers)) = r%layers
            call move_alloc(grown, r%layers)
        end if
        r%changes = r%changes + 1
        r%layers(id)%version = r%changes
        r%layers(id)%count = count
        r%layers(id)%shapes = shapes(:, 1:count)
    end subroutine cpu_layer_set

    subroutine cpu_layer_release(r, id)
        type(gfx_cpu_t), intent(inout) :: r
        integer, intent(in) :: id
        if (.not. allocated(r%layers)) return
        if (id < 1 .or. id > size(r%layers)) return
        r%layers(id)%count = 0
        r%changes = r%changes + 1
        r%layers(id)%version = r%changes
        if (allocated(r%layers(id)%shapes)) deallocate (r%layers(id)%shapes)
    end subroutine cpu_layer_release

    ! --- drawing ------------------------------------------------------------------

    subroutine cpu_render(r, list)
        !! The frame is in r%rgba, all of it. r%areas tells what changed.
        type(gfx_cpu_t), intent(inout) :: r
        type(gfx_list_t), intent(in) :: list
        integer(int64), allocatable :: sums(:, :)
        logical, allocatable :: changed(:, :)
        integer :: ty
        if (r%width /= list%width .or. r%height /= list%height .or. &
            .not. allocated(r%rgba)) then
            if (allocated(r%rgba)) deallocate (r%rgba)
            r%width = list%width
            r%height = list%height
            allocate (r%rgba(4, r%width, r%height))
            if (allocated(r%sums)) deallocate (r%sums)
        end if
        allocate (sums((r%width - 1) / TILE + 1, (r%height - 1) / TILE + 1))
        call sum_list(r, list, sums)
        allocate (changed(size(sums, 1), size(sums, 2)), source=.true.)
        if (allocated(r%sums)) changed = sums /= r%sums
        call move_alloc(sums, r%sums)
        ! Rows of tiles own disjoint pixels, so they are drawn in parallel and
        ! each pixel still receives its fragments in list order.
        !$omp parallel do schedule(dynamic)
        do ty = 1, size(changed, 2)
            call render_row(r, list, ty, changed(:, ty))
        end do
        !$omp end parallel do
        call note_areas(r, changed)
    end subroutine cpu_render

    subroutine next_run(marks, first, last)
        !! The next neighbouring tiles with a mark behind `last`, first = 0: none.
        logical, intent(in) :: marks(:)
        integer, intent(out) :: first
        integer, intent(inout) :: last
        integer :: k
        first = 0
        do k = last + 1, size(marks)
            if (marks(k)) then
                if (first == 0) first = k
                last = k
            else if (first > 0) then
                return
            end if
        end do
    end subroutine next_run

    subroutine note_areas(r, changed)
        type(gfx_cpu_t), intent(inout) :: r
        logical, intent(in) :: changed(:, :)
        integer, allocatable :: more(:, :)
        integer :: ty, first, last, k, a(4)
        r%nareas = 0
        if (.not. allocated(r%areas)) allocate (r%areas(4, 32))
        do ty = 1, size(changed, 2)
            last = 0
            rows: do
                call next_run(changed(:, ty), first, last)
                if (first == 0) exit
                a = [(first - 1) * TILE, (ty - 1) * TILE, 0, 0]
                a(3) = min(r%width, last * TILE) - a(1)
                a(4) = min(r%height, ty * TILE) - a(2)
                ! The same columns as in the row above make one area.
                do k = 1, r%nareas
                    if (r%areas(1, k) == a(1) .and. r%areas(3, k) == a(3) .and. &
                        r%areas(2, k) + r%areas(4, k) == a(2)) then
                        r%areas(4, k) = r%areas(4, k) + a(4)
                        cycle rows
                    end if
                end do
                if (r%nareas == size(r%areas, 2)) then
                    allocate (more(4, 2 * r%nareas))
                    more(:, 1:r%nareas) = r%areas
                    call move_alloc(more, r%areas)
                end if
                r%nareas = r%nareas + 1
                r%areas(:, r%nareas) = a
            end do rows
        end do
    end subroutine note_areas

    ! --- sums of the tiles ---------------------------------------------------------

    pure subroutine add(total, value)
        !! No two values lead from one sum to the same next one, and the order
        !! counts. The product stays below 2**63.
        integer(int64), intent(inout) :: total
        integer(int64), intent(in) :: value
        integer(int64), parameter :: LOW = int(z'7FFFFFFF', int64), FACTOR = int(z'5BD1E994', int64)
        total = ieor(ishftc(total, 23), value)
        total = ieor(total, iand(total, LOW) * FACTOR)
    end subroutine add

    pure subroutine add_reals(total, v)
        integer(int64), intent(inout) :: total
        real(c_float), intent(in) :: v(:)
        integer :: k
        do k = 1, size(v)
            call add(total, int(transfer(v(k), 0_c_int32_t), int64))
        end do
    end subroutine add_reals

    subroutine sum_list(r, list, sums)
        type(gfx_cpu_t), intent(in) :: r
        type(gfx_list_t), intent(in) :: list
        integer(int64), intent(out) :: sums(:, :)
        integer :: b, k, area(4)
        integer(int64) :: start, own
        start = 0
        call add_reals(start, list%clear)
        sums = start
        do b = 1, list%nbatches
            associate (bt => list%batches(b))
                if (bt%count <= 0 .or. bt%clip(3) <= 0 .or. bt%clip(4) <= 0) cycle
                select case (bt%kind)
                case (GFX_SHAPES)
                    start = bt%kind
                    call add_reals(start, bt%view)
                    do k = bt%first + 1, bt%first + bt%count
                        area = shape_area(list%shapes(:, k), bt%view)
                        call keep_inside(area, r, bt%clip)
                        if (area(1) > area(2) .or. area(3) > area(4)) cycle
                        own = start
                        call add_reals(own, list%shapes(:, k))
                        call add_to_tiles(sums, area, bt%clip, own)
                    end do
                case (GFX_LAYER)
                    if (.not. allocated(r%layers)) cycle
                    if (bt%layer > size(r%layers)) cycle
                    own = bt%kind
                    call add_reals(own, bt%view)
                    call add(own, int(bt%count, int64))
                    call add(own, r%layers(bt%layer)%version)
                    area = [0, r%width - 1, 0, r%height - 1]
                    call keep_inside(area, r, bt%clip)
                    call add_to_tiles(sums, area, bt%clip, own)
                case (GFX_TEXTURED)
                    call sum_pictures(r, list, bt, sums)
                end select
            end associate
        end do
    end subroutine sum_list

    subroutine add_to_tiles(sums, area, clip, own)
        !! The clip counts where its edge crosses the tile.
        integer(int64), intent(inout) :: sums(:, :)
        integer, intent(in) :: area(4), clip(4)
        integer(int64), intent(in) :: own
        integer :: tx, ty
        do ty = area(3) / TILE, area(4) / TILE
            do tx = area(1) / TILE, area(2) / TILE
                call add(sums(tx + 1, ty + 1), own)
                call add_clip(sums(tx + 1, ty + 1), clip, tx, ty)
            end do
        end do
    end subroutine add_to_tiles

    subroutine add_clip(total, clip, tx, ty)
        integer(int64), intent(inout) :: total
        integer, intent(in) :: clip(4), tx, ty
        call add(total, int(max(0, clip(1) - tx * TILE), int64))
        call add(total, int(max(0, clip(2) - ty * TILE), int64))
        call add(total, int(min(TILE, clip(1) + clip(3) - tx * TILE), int64))
        call add(total, int(min(TILE, clip(2) + clip(4) - ty * TILE), int64))
    end subroutine add_clip

    subroutine sum_pictures(r, list, bt, sums)
        type(gfx_cpu_t), intent(in) :: r
        type(gfx_list_t), intent(in) :: list
        type(gfx_batch_t), intent(in) :: bt
        integer(int64), intent(inout) :: sums(:, :)
        integer(int64) :: start, own
        integer :: k, c, area(4)
        real(c_float) :: box(4), uv(4)
        if (.not. allocated(r%textures)) return
        if (bt%texture < 1 .or. bt%texture > size(r%textures)) return
        if (r%textures(bt%texture)%width <= 0) return
        start = bt%kind + merge(8, 0, bt%linear)
        call add(start, int(bt%texture, int64))
        k = bt%first + 1
        do while (k <= bt%first + bt%count)
            own = start
            if (k + 5 <= bt%first + bt%count) then
                if (is_upright(list, list%idx(k:k + 5), box, uv)) then
                    call add_reals(own, box)
                    call add_reals(own, uv)
                    call add_reals(own, list%verts(5:8, list%idx(k) + 1))
                    area = pixels_between(box(1:2), box(3:4))
                    call keep_inside(area, r, bt%clip)
                    call add_picture(r%textures(bt%texture), sums, area, bt%clip, own, box, uv)
                    k = k + 6
                    cycle
                end if
            end if
            do c = k, k + 2
                call add_reals(own, list%verts(:, list%idx(c) + 1))
            end do
            call add(own, r%textures(bt%texture)%newest)
            area = triangle_area(list, list%idx(k:k + 2))
            call keep_inside(area, r, bt%clip)
            call add_to_tiles(sums, area, bt%clip, own)
            k = k + 3
        end do
    end subroutine sum_pictures

    subroutine add_picture(t, sums, area, clip, own, box, uv)
        !! For each tile the versions of the texels that it shows.
        type(cpu_texture_t), intent(in) :: t
        integer(int64), intent(inout) :: sums(:, :)
        integer, intent(in) :: area(4), clip(4)
        integer(int64), intent(in) :: own
        real(c_float), intent(in) :: box(4), uv(4)
        integer :: tx, ty, a, b, columns(2), rows(2)
        do ty = area(3) / TILE, area(4) / TILE
            rows = texel_tiles(max(area(3), ty * TILE), min(area(4), (ty + 1) * TILE - 1), &
                box(2), box(4), uv(2), uv(4), t%height)
            do tx = area(1) / TILE, area(2) / TILE
                columns = texel_tiles(max(area(1), tx * TILE), min(area(2), (tx + 1) * TILE - 1), &
                    box(1), box(3), uv(1), uv(3), t%width)
                call add(sums(tx + 1, ty + 1), own)
                call add_clip(sums(tx + 1, ty + 1), clip, tx, ty)
                do b = rows(1), rows(2)
                    do a = columns(1), columns(2)
                        call add(sums(tx + 1, ty + 1), t%version(a, b))
                    end do
                end do
            end do
        end do
    end subroutine add_picture

    pure function texel_tiles(p0, p1, x0, x1, u0, u1, n) result(tiles)
        !! First and last tile of the texels behind the pixels p0 to p1 of a
        !! picture from x0 to x1, with the neighbours that smoothing needs.
        integer, intent(in) :: p0, p1, n
        real(c_float), intent(in) :: x0, x1, u0, u1
        integer :: tiles(2)
        real :: a, b, du
        du = (u1 - u0) * real(n) / (x1 - x0)
        a = u0 * real(n) + (real(p0) + 0.5 - x0) * du
        b = u0 * real(n) + (real(p1) + 0.5 - x0) * du
        tiles(1) = min(n - 1, max(0, int(floor(min(a, b))) - 2)) / TILE + 1
        tiles(2) = min(n - 1, max(0, int(floor(max(a, b))) + 2)) / TILE + 1
    end function texel_tiles

    ! --- places ---------------------------------------------------------------------

    pure function pixels_between(lo, hi) result(area)
        !! x0, x1, y0, y1 of the pixels whose centres lie in [lo, hi).
        real, intent(in) :: lo(2), hi(2)
        integer :: area(4)
        area = [int(ceiling(lo(1) - 0.5)), int(ceiling(hi(1) - 0.5)) - 1, &
            int(ceiling(lo(2) - 0.5)), int(ceiling(hi(2) - 0.5)) - 1]
    end function pixels_between

    pure subroutine keep_inside(area, r, clip)
        integer, intent(inout) :: area(4)
        type(gfx_cpu_t), intent(in) :: r
        integer, intent(in) :: clip(4)
        area(1) = max(area(1), clip(1), 0)
        area(2) = min(area(2), clip(1) + clip(3) - 1, r%width - 1)
        area(3) = max(area(3), clip(2), 0)
        area(4) = min(area(4), clip(2) + clip(4) - 1, r%height - 1)
    end subroutine keep_inside

    pure function shape_area(s, view) result(area)
        !! The quad of shape.vert.
        real(c_float), intent(in) :: s(16), view(12)
        integer :: area(4)
        real :: a(2), b(2), d
        select case (nint(s(15)))
        case (GFX_RECT)
            a = s(1:2)
            b = s(1:2) + s(3:4)
            if (s(13) > 0.0 .or. s(14) /= aint(s(14))) then
                a = a - 1.0
                b = b + 1.0
            end if
            area = pixels_between(a, b)
        case (GFX_LINE)
            a = view(5) * s(1:2) + view(6:7)
            b = view(5) * s(3:4) + view(6:7)
            d = 0.5 * s(14) * merge(view(10), 1.0_c_float, s(16) > 0.5) + 1.0
            area = pixels_between(min(a, b) - d, max(a, b) + d)
        case default
            a = view(5) * s(1:2) + view(6:7)
            d = 0.5 * disc_size(s, view) + 1.0
            area = pixels_between(a - d, a + d)
        end select
    end function shape_area

    pure real function disc_size(s, view)
        real(c_float), intent(in) :: s(16), view(12)
        disc_size = max(s(3) * merge(view(8), view(10), s(16) > 0.5), view(9))
    end function disc_size

    pure function triangle_area(list, tri) result(area)
        type(gfx_list_t), intent(in) :: list
        integer(c_int32_t), intent(in) :: tri(3)
        integer :: area(4), k
        real :: v(2, 3)
        do k = 1, 3
            v(:, k) = list%verts(1:2, tri(k) + 1)
        end do
        area = pixels_between(minval(v, dim=2), maxval(v, dim=2))
    end function triangle_area

    logical function is_upright(list, qidx, box, uv) result(ok)
        !! Two triangles that show a rectangle of the texture upright, as glyphs
        !! and pictures do. box and uv: left, top, right, bottom.
        type(gfx_list_t), intent(in) :: list
        integer(c_int32_t), intent(in) :: qidx(6)
        real(c_float), intent(out) :: box(4), uv(4)
        integer :: i1, i3
        ok = .false.
        box = 0.0
        uv = 0.0
        if (qidx(1) /= qidx(4) .or. qidx(3) /= qidx(5)) return
        i1 = qidx(2) + 1
        i3 = qidx(6) + 1
        box = [list%verts(1:2, qidx(1) + 1), list%verts(1:2, qidx(3) + 1)]
        uv = [list%verts(3:4, qidx(1) + 1), list%verts(3:4, qidx(3) + 1)]
        if (box(3) <= box(1) .or. box(4) <= box(2)) return
        ok = list%verts(2, i1) == box(2) .and. list%verts(1, i1) == box(3) .and. &
            list%verts(1, i3) == box(1) .and. list%verts(2, i3) == box(4) .and. &
            list%verts(4, i1) == uv(2) .and. list%verts(3, i1) == uv(3) .and. &
            list%verts(3, i3) == uv(1) .and. list%verts(4, i3) == uv(4)
    end function is_upright

    ! --- painting -------------------------------------------------------------------

    subroutine render_row(r, list, ty, changed)
        type(gfx_cpu_t), intent(inout) :: r
        type(gfx_list_t), intent(in) :: list
        integer, intent(in) :: ty
        logical, intent(in) :: changed(:)
        integer :: first, last
        last = 0
        do
            call next_run(changed, first, last)
            if (first == 0) return
            call render_part(r, list, (first - 1) * TILE, min(r%width, last * TILE) - 1, &
                (ty - 1) * TILE, min(r%height, ty * TILE) - 1)
        end do
    end subroutine render_row

    subroutine render_part(r, list, column0, column1, row0, row1)
        !! The whole list, drawn into this rectangle only.
        type(gfx_cpu_t), intent(inout) :: r
        type(gfx_list_t), intent(in) :: list
        integer, intent(in) :: column0, column1, row0, row1
        integer :: b, k, clip(4), top, bottom, left, right
        call fill_area(r, colour_pixel(real(list%clear)), column0, column1, row0, row1)
        do b = 1, list%nbatches
            associate (bt => list%batches(b))
                if (bt%count <= 0 .or. bt%clip(3) <= 0 .or. bt%clip(4) <= 0) cycle
                top = max(bt%clip(2), row0)
                bottom = min(bt%clip(2) + bt%clip(4) - 1, row1)
                left = max(bt%clip(1), column0)
                right = min(bt%clip(1) + bt%clip(3) - 1, column1)
                if (bottom < top .or. right < left) cycle
                clip = [left, top, right - left + 1, bottom - top + 1]
                select case (bt%kind)
                case (GFX_SHAPES)
                    do k = bt%first + 1, bt%first + bt%count
                        call draw_shape(r, list%shapes(:, k), clip, bt%view)
                    end do
                case (GFX_LAYER)
                    if (.not. allocated(r%layers)) cycle
                    if (bt%layer > size(r%layers)) cycle
                    do k = 1, min(bt%count, r%layers(bt%layer)%count)
                        call draw_shape(r, r%layers(bt%layer)%shapes(:, k), clip, bt%view)
                    end do
                case (GFX_TEXTURED)
                    k = bt%first + 1
                    do while (k <= bt%first + bt%count)
                        if (k + 5 <= bt%first + bt%count) then
                            if (try_draw_quad(r, list, list%idx(k:k + 5), bt%texture, bt%linear, &
                                clip)) then
                                k = k + 6
                                cycle
                            end if
                        end if
                        call draw_triangle(r, list, list%idx(k:k + 2), bt%texture, bt%linear, &
                            clip)
                        k = k + 3
                    end do
                end select
            end associate
        end do
    end subroutine render_part

    subroutine fill_area(r, c, x0, x1, y0, y1)
        !! One premultiplied colour over an area.
        type(gfx_cpu_t), intent(inout), target :: r
        integer(int32), intent(in) :: c
        integer, intent(in) :: x0, x1, y0, y1
        integer(int32), pointer, contiguous :: frame(:, :)
        integer :: y
        if (x0 > x1 .or. y0 > y1 .or. c == 0) return
        call c_f_pointer(c_loc(r%rgba), frame, [r%width, r%height])
        if (iand(ishft(c, -24), 255) == 255) then
            ! A copy of the first row costs less than writing each pixel.
            call row_fill(x1 - x0 + 1, frame(x0 + 1:x1 + 1, y0 + 1), c)
            do y = y0 + 2, y1 + 1
                call row_copy(x1 - x0 + 1, frame(x0 + 1:x1 + 1, y), frame(x0 + 1:x1 + 1, y0 + 1))
            end do
        else
            do y = y0, y1
                call paint_run(r, c, x0, x1, y)
            end do
        end if
    end subroutine fill_area

    subroutine paint_run(r, c, x0, x1, y)
        !! One premultiplied colour over the pixels x0 to x1 of a row, two at a
        !! time where they share a number of 64 bits.
        type(gfx_cpu_t), intent(inout), target :: r
        integer(int32), intent(in) :: c
        integer, intent(in) :: x0, x1, y
        integer(int32), pointer, contiguous :: pixels(:)
        integer(int64), pointer, contiguous :: pairs(:)
        integer :: first, last, a, b
        if (x0 > x1 .or. c == 0) return
        call c_f_pointer(c_loc(r%rgba), pixels, [r%width * r%height])
        first = y * r%width + x0
        last = y * r%width + x1
        if (iand(ishft(c, -24), 255) == 255) then
            call row_fill(last - first + 1, pixels(first + 1:last + 1), c)
            return
        end if
        if (mod(first, 2) == 1) then
            pixels(first + 1) = over(c, pixels(first + 1))
            first = first + 1
        end if
        if (mod(last, 2) == 0 .and. last >= first) then
            pixels(last + 1) = over(c, pixels(last + 1))
            last = last - 1
        end if
        a = first / 2 + 1
        b = (last + 1) / 2
        if (b < a) return
        call c_f_pointer(c_loc(r%rgba), pairs, [r%width * r%height / 2])
        call row_pairs(b - a + 1, pairs(a:b), c)
    end subroutine paint_run

    subroutine draw_shape(r, s, clip, view)
        !! shape.vert's quad and shape.frag's coverage. Each row has a middle
        !! part of one colour, which needs no coverage, and edges beside it.
        type(gfx_cpu_t), intent(inout) :: r
        real(c_float), intent(in) :: s(16), view(12)
        integer, intent(in) :: clip(4)
        real :: geo(4), fill(4), stroke(4), p(4), centre
        integer :: kind, area(4), y, x0, x1, m0, m1
        geo = s(1:4)
        fill = s(5:8)
        stroke = s(9:12)
        p = s(13:16)
        kind = nint(p(3))
        area = shape_area(s, view)
        call keep_inside(area, r, clip)
        if (area(1) > area(2) .or. area(3) > area(4)) return
        select case (kind)
        case (GFX_RECT)
            if (p(4) <= 0.5 .and. p(1) <= 0.0 .and. p(2) <= 0.0) then
                call fill_area(r, colour_pixel(premul(fill, 1.0)), area(1), area(2), area(3), area(4))
                return
            end if
        case (GFX_LINE)
            geo = [view(5) * s(1:2) + view(6:7), view(5) * s(3:4) + view(6:7)]
            p(2) = p(2) * merge(view(10), 1.0_c_float, p(4) > 0.5)
        case default
            geo = [view(5) * s(1:2) + view(6:7), 0.5 * disc_size(s, view), 0.0]
        end select
        do y = area(3), area(4)
            x0 = area(1)
            x1 = area(2)
            m0 = x1 + 1
            m1 = x1
            centre = 0.0
            select case (kind)
            case (GFX_RECT)
                if (p(4) <= 0.5) call box_row(geo, p, y, centre, m0, m1)
            case (GFX_LINE)
                call line_row(geo, p(2), y, x0, x1)
                m0 = x1 + 1
                m1 = x1
            case default
                call disc_row(geo, y, centre, x0, x1, m0, m1)
            end select
            m0 = max(m0, x0)
            m1 = min(m1, x1)
            if (m0 > m1) then
                call shade_run(x0, x1)
            else
                call shade_run(x0, m0 - 1)
                call paint_run(r, colour_pixel(shade(kind, [centre, y + 0.5], geo, fill, stroke, p, 0, y)), &
                    m0, m1, y)
                call shade_run(m1 + 1, x1)
            end if
        end do
    contains
        subroutine shade_run(from, to)
            integer, intent(in) :: from, to
            integer :: x
            do x = from, to
                call blend(r, x, y, shade(kind, [x + 0.5, y + 0.5], geo, fill, stroke, p, x, y))
            end do
        end subroutine shade_run
    end subroutine draw_shape

    pure subroutine box_row(geo, p, y, centre, m0, m1)
        !! The part of a row in which round_box does not depend on x, or is so
        !! far inside that the colour is that of the fill.
        real, intent(in) :: geo(4), p(4)
        integer, intent(in) :: y
        real, intent(out) :: centre
        integer, intent(out) :: m0, m1
        real :: half(2), radius, dy, deep, reach
        half = 0.5 * geo(3:4)
        radius = min(p(1), min(half(1), half(2)))
        centre = geo(1) + half(1)
        dy = abs(y + 0.5 - geo(2) - half(2)) - half(2) + radius
        deep = radius - max(p(2), 0.0) - 0.5
        reach = min(dy, 0.0)
        if (dy <= min(deep, 0.0)) reach = min(deep, 0.0)
        reach = reach + half(1) - radius - ROUNDING
        m0 = ceiling(centre - reach - 0.5)
        m1 = floor(centre + reach - 0.5)
        if (reach < 0.0) m1 = m0 - 1
    end subroutine box_row

    pure subroutine line_row(geo, width, y, x0, x1)
        !! Takes away the pixels of a row that are too far from the line.
        real, intent(in) :: geo(4), width
        integer, intent(in) :: y
        integer, intent(inout) :: x0, x1
        real :: ab(2), middle, reach
        ab = geo(3:4) - geo(1:2)
        if (abs(ab(2)) < 1e-3) return
        middle = geo(1) + (y + 0.5 - geo(2)) * ab(1) / ab(2)
        reach = (0.5 * width + 1.0) * norm2(ab) / abs(ab(2)) + 1.0
        if (abs(middle) + reach > 1e8) return
        x0 = max(x0, floor(middle - reach))
        x1 = min(x1, ceiling(middle + reach))
    end subroutine line_row

    pure subroutine disc_row(geo, y, centre, x0, x1, m0, m1)
        real, intent(in) :: geo(4)
        integer, intent(in) :: y
        real, intent(out) :: centre
        integer, intent(inout) :: x0, x1
        integer, intent(out) :: m0, m1
        real :: dy, reach
        centre = geo(1)
        dy = y + 0.5 - geo(2)
        reach = sqrt(max((geo(3) + 1.0)**2 - dy**2, 0.0)) + 1.0
        x0 = max(x0, floor(centre - reach))
        x1 = min(x1, ceiling(centre + reach))
        m0 = x1 + 1
        m1 = x1
        if (geo(3) - 0.5 <= abs(dy)) return
        reach = sqrt((geo(3) - 0.5)**2 - dy**2) - ROUNDING
        m0 = ceiling(centre - reach - 0.5)
        m1 = floor(centre + reach - 0.5)
    end subroutine disc_row

    function shade(kind, px, geo, fill, stroke, p, ix, iy) result(o)
        !! shape.frag: premultiplied colour of one fragment.
        integer, intent(in) :: kind, ix, iy
        real, intent(in) :: px(2), geo(4), fill(4), stroke(4), p(4)
        real :: o(4), half(2), d, outer, inner, ab(2), t, r, bw
        select case (kind)
        case (GFX_RECT)
            if (p(4) > 0.5) then
                if (mod(ix + iy, 2) == 0) then
                    o = premul(fill, 1.0)
                else
                    o = premul(stroke, 1.0)
                end if
                return
            end if
            r = p(1)
            bw = p(2)
            if (r <= 0.0 .and. bw <= 0.0) then
                o = premul(fill, 1.0)
                return
            end if
            half = 0.5 * geo(3:4)
            d = round_box(px - (geo(1:2) + half), half, min(r, min(half(1), half(2))))
            outer = clamp01(0.5 - d)
            if (bw > 0.0) then
                inner = clamp01(0.5 - (d + bw))
            else
                inner = outer
            end if
            o = premul(fill, inner) + premul(stroke, outer - inner)
        case (GFX_LINE)
            ab = geo(3:4) - geo(1:2)
            t = clamp01(dot_product(px - geo(1:2), ab) / max(dot_product(ab, ab), 1e-6))
            d = norm2(px - geo(1:2) - t * ab) - 0.5 * p(2)
            o = premul(fill + (stroke - fill) * t, clamp01(0.5 - d))
        case default
            d = norm2(px - geo(1:2)) - geo(3)
            o = premul(fill, clamp01(0.5 - d))
        end select
    end function shade

    pure real function round_box(q, half, r)
        real, intent(in) :: q(2), half(2), r
        real :: d(2)
        d = abs(q) - half + r
        round_box = norm2(max(d, 0.0)) + min(max(d(1), d(2)), 0.0) - r
    end function round_box

    pure function premul(c, coverage) result(o)
        real, intent(in) :: c(4), coverage
        real :: o(4)
        o = [c(1:3) * c(4), c(4)] * coverage
    end function premul

    pure real function clamp01(v)
        real, intent(in) :: v
        clamp01 = max(0.0, min(1.0, v))
    end function clamp01

    logical function try_draw_quad(r, list, qidx, texture, linear, clip) result(handled)
        !! Fast path for axis-aligned textured quads (glyphs and images), with
        !! draw_triangle's top-left rule. Texels at their own size are read in
        !! place, others sampled into a row first.
        type(gfx_cpu_t), intent(inout), target :: r
        type(gfx_list_t), intent(in) :: list
        integer(c_int32_t), intent(in) :: qidx(6)
        integer, intent(in) :: texture, clip(4)
        logical, intent(in) :: linear
        integer(int32), pointer, contiguous :: frame(:, :), tex(:, :)
        type(tint_t) :: tint
        integer :: area(4), w, h, shift(2)
        real(c_float) :: box(4), uv(4)
        real :: col(4), base(2), step(2)
        logical :: at_own_size

        handled = .false.
        if (.not. is_upright(list, qidx, box, uv)) return
        if (.not. allocated(r%textures)) return
        if (texture < 1 .or. texture > size(r%textures)) return
        w = r%textures(texture)%width
        h = r%textures(texture)%height
        if (w <= 0 .or. h <= 0) return
        handled = .true.
        area = pixels_between(box(1:2), box(3:4))
        call keep_inside(area, r, clip)
        if (area(1) > area(2) .or. area(3) > area(4)) return
        col = list%verts(5:8, qidx(1) + 1)
        if (col(4) <= 0.0) return
        tint%straight = nint(max(0.0, min(1.0, col)) * 255.0)
        tint%premultiplied = colour_pixel(premul(max(0.0, min(1.0, col)), 1.0))
        tint%plain = all(tint%straight(1:3) == 255)

        call c_f_pointer(c_loc(r%rgba), frame, [r%width, r%height])
        call c_f_pointer(c_loc(r%textures(texture)%rgba), tex, [w, h])
        step = (uv(3:4) - uv(1:2)) * real([w, h]) / (box(3:4) - box(1:2))
        ! Texel at the left and top edge of the frame.
        base = uv(1:2) * real([w, h]) - box(1:2) * step
        shift = nint(base)
        at_own_size = all(step == 1.0) .and. all(base == real(shift)) .and. &
            area(1) + shift(1) >= 0 .and. area(2) + shift(1) < w .and. &
            area(3) + shift(2) >= 0 .and. area(4) + shift(2) < h
        if (at_own_size) then
            call paint_texels(frame, tex, r%textures(texture)%opaque, tint, shift, area)
        else
            call paint_samples(frame, tex, tint, linear, area, box(1:2), uv(1:2) * real([w, h]), step)
        end if
    end function try_draw_quad

    subroutine paint_texels(frame, tex, opaque, tint, shift, area)
        !! Texel (x, y) + shift for each pixel.
        integer(int32), intent(inout), contiguous :: frame(:, :)
        integer(int32), intent(in), contiguous :: tex(:, :)
        logical, intent(in) :: opaque(:, :) ! tiles of texels
        type(tint_t), intent(in) :: tint
        integer, intent(in) :: shift(2), area(4)
        integer :: y, ty, a, b, n
        logical :: changes_nothing
        a = area(1) + shift(1)
        b = area(2) + shift(1)
        n = b - a + 1
        changes_nothing = tint%plain .and. tint%straight(4) == 255
        do y = area(3), area(4)
            ty = y + shift(2)
            if (changes_nothing) then
                if (all(opaque(a / TILE + 1:b / TILE + 1, ty / TILE + 1))) then
                    call row_copy(n, frame(area(1) + 1:area(2) + 1, y + 1), tex(a + 1:b + 1, ty + 1))
                    cycle
                end if
            end if
            call row_texels(n, frame(area(1) + 1:area(2) + 1, y + 1), tex(a + 1:b + 1, ty + 1), tint)
        end do
    end subroutine paint_texels

    subroutine paint_samples(frame, tex, tint, linear, area, corner, first, step)
        !! The nearest texel, or four of them weighted in 256 steps, as GPUs do.
        integer(int32), intent(inout), contiguous :: frame(:, :)
        integer(int32), intent(in), contiguous :: tex(:, :)
        type(tint_t), intent(in) :: tint
        logical, intent(in) :: linear
        integer, intent(in) :: area(4)
        real, intent(in) :: corner(2), first(2), step(2)
        integer(int32) :: line(area(2) - area(1) + 1)
        integer :: left(area(2) - area(1) + 1), right(area(2) - area(1) + 1), part(area(2) - area(1) + 1)
        integer :: i, n, y, top, bottom, down, w, h
        n = size(line)
        w = size(tex, 1)
        h = size(tex, 2)
        do i = 1, n
            call neighbours(first(1) + (area(1) + i - 0.5 - corner(1)) * step(1), w, linear, left(i), right(i), part(i))
        end do
        do y = area(3), area(4)
            call neighbours(first(2) + (y + 0.5 - corner(2)) * step(2), h, linear, top, bottom, down)
            if (linear) then
                call mix_row(n, line, tex(:, top), tex(:, bottom), left, right, part, down)
            else
                do i = 1, n
                    line(i) = tex(left(i), top)
                end do
            end if
            call row_texels(n, frame(area(1) + 1:area(2) + 1, y + 1), line, tint)
        end do
    end subroutine paint_samples

    pure subroutine neighbours(at, n, linear, a, b, part)
        !! Texels (from 1) beside the place `at`, and the weight of the second one.
        real, intent(in) :: at
        integer, intent(in) :: n
        logical, intent(in) :: linear
        integer, intent(out) :: a, b, part
        integer :: k
        if (linear) then
            k = floor((at - 0.5) * 256.0 + 0.5)
            part = iand(k, 255)
            a = shifta(k, 8)
        else
            part = 0
            a = floor(at)
        end if
        b = min(n - 1, max(0, a + 1)) + 1
        a = min(n - 1, max(0, a)) + 1
    end subroutine neighbours

    pure subroutine mix_row(n, line, upper, lower, left, right, part, down)
        integer, intent(in) :: n, left(n), right(n), part(n), down
        integer(int32), intent(out) :: line(n)
        integer(int32), intent(in) :: upper(:), lower(:)
        integer(int64), parameter :: LOW = int(z'00FF00FF', int64), HALF = int(z'00800080', int64)
        integer(int64) :: t(4), w(4), a, b
        integer :: i
        do i = 1, n
            t(1) = upper(left(i))
            t(2) = upper(right(i))
            t(3) = lower(left(i))
            t(4) = lower(right(i))
            if (t(1) == t(2) .and. t(1) == t(3) .and. t(1) == t(4)) then
                line(i) = upper(left(i))
                cycle
            end if
            w(4) = (part(i) * down + 128) / 256
            w(3) = down - w(4)
            w(2) = part(i) - w(4)
            w(1) = 256 - part(i) - w(3)
            a = iand(t(1), LOW) * w(1) + iand(t(2), LOW) * w(2) + iand(t(3), LOW) * w(3) + &
                iand(t(4), LOW) * w(4) + HALF
            b = iand(ishft(t(1), -8), LOW) * w(1) + iand(ishft(t(2), -8), LOW) * w(2) + &
                iand(ishft(t(3), -8), LOW) * w(3) + iand(ishft(t(4), -8), LOW) * w(4) + HALF
            line(i) = ior(int(iand(ishft(a, -8), LOW), int32), ishft(int(iand(ishft(b, -8), LOW), int32), 8))
        end do
    end subroutine mix_row

    subroutine draw_triangle(r, list, tri, texture, linear, clip)
        !! textured.frag over one triangle: colour times texel, premultiplied.
        type(gfx_cpu_t), intent(inout) :: r
        type(gfx_list_t), intent(in) :: list
        integer(c_int32_t), intent(in) :: tri(3)
        integer, intent(in) :: texture, clip(4)
        logical, intent(in) :: linear
        real :: v(2, 3), uv(2, 3), col(4), area, w(3), px(2), tex(4), c(4)
        integer :: box(4), x, y, k
        do k = 1, 3
            v(:, k) = list%verts(1:2, tri(k) + 1)
            uv(:, k) = list%verts(3:4, tri(k) + 1)
        end do
        box = triangle_area(list, tri)
        call keep_inside(box, r, clip)
        if (box(1) > box(2) .or. box(3) > box(4)) return
        col = list%verts(5:8, tri(1) + 1)
        area = edge(v(:, 1), v(:, 2), v(:, 3))
        if (area == 0.0) return
        do y = box(3), box(4)
            do x = box(1), box(2)
                px = [x + 0.5, y + 0.5]
                w(1) = edge(v(:, 2), v(:, 3), px) / area
                w(2) = edge(v(:, 3), v(:, 1), px) / area
                w(3) = edge(v(:, 1), v(:, 2), px) / area
                if (.not. inside(w, v, area)) cycle
                tex = sample(r, texture, w(1) * uv(:, 1) + w(2) * uv(:, 2) + w(3) * uv(:, 3), &
                    linear)
                c = col * tex
                call blend(r, x, y, [c(1:3) * c(4), c(4)])
            end do
        end do
    end subroutine draw_triangle

    pure real function edge(a, b, p)
        real, intent(in) :: a(2), b(2), p(2)
        edge = (b(1) - a(1)) * (p(2) - a(2)) - (b(2) - a(2)) * (p(1) - a(1))
    end function edge

    pure logical function inside(w, v, area)
        !! Barycentric inside test with the top-left rule on shared edges.
        real, intent(in) :: w(3), v(2, 3), area
        integer :: k, a, b
        real :: e(2)
        inside = .true.
        do k = 1, 3
            if (w(k) > 0.0) cycle
            if (w(k) < 0.0) then
                inside = .false.
                return
            end if
            ! On the edge opposite vertex k: owned when it is a top or left edge.
            a = mod(k, 3) + 1
            b = mod(k + 1, 3) + 1
            e = v(:, b) - v(:, a)
            if (area < 0.0) e = -e
            if (.not. ((e(2) == 0.0 .and. e(1) > 0.0) .or. e(2) < 0.0)) then
                inside = .false.
                return
            end if
        end do
    end function inside

    function sample(r, id, uv, linear) result(c)
        !! Straight RGBA 0..1 at uv, clamped to the edge.
        type(gfx_cpu_t), intent(in) :: r
        integer, intent(in) :: id
        real, intent(in) :: uv(2)
        logical, intent(in) :: linear
        real :: c(4), fx, fy, tx, ty
        integer :: w, h, i0, j0, i1, j1
        c = [1.0, 1.0, 1.0, 1.0]
        if (.not. allocated(r%textures)) return
        if (id < 1 .or. id > size(r%textures)) return
        w = r%textures(id)%width
        h = r%textures(id)%height
        if (w == 0) return
        if (.not. linear) then
            i0 = min(w - 1, max(0, int(floor(uv(1) * w))))
            j0 = min(h - 1, max(0, int(floor(uv(2) * h))))
            c = texel(i0, j0)
            return
        end if
        fx = uv(1) * w - 0.5
        fy = uv(2) * h - 0.5
        i0 = int(floor(fx))
        j0 = int(floor(fy))
        tx = fx - i0
        ty = fy - j0
        i1 = min(w - 1, max(0, i0 + 1))
        j1 = min(h - 1, max(0, j0 + 1))
        i0 = min(w - 1, max(0, i0))
        j0 = min(h - 1, max(0, j0))
        c = (1 - ty) * ((1 - tx) * texel(i0, j0) + tx * texel(i1, j0)) + &
            ty * ((1 - tx) * texel(i0, j1) + tx * texel(i1, j1))
    contains
        function texel(i, j) result(t)
            integer, intent(in) :: i, j
            real :: t(4)
            t = real(iand(int(r%textures(id)%rgba(:, i + 1, j + 1)), 255)) / 255.0
        end function texel
    end function sample

    subroutine blend(r, x, y, src)
        !! Premultiplied source over the destination.
        type(gfx_cpu_t), intent(inout) :: r
        integer, intent(in) :: x, y
        real, intent(in) :: src(4)
        integer(int32) :: s
        s = colour_pixel(src)
        if (s == 0) return
        r%rgba(:, x + 1, y + 1) = transfer(over(s, transfer(r%rgba(:, x + 1, y + 1), s)), r%rgba(:, 1, 1))
    end subroutine blend

end module fortgfx_cpu
