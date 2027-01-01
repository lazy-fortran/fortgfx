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
    !! of the last frame keeps its pixels. What lies below an opaque item that
    !! covers the whole tile is neither summed nor painted.
    use iso_c_binding, only: c_float, c_int32_t, c_ptr, c_null_ptr, c_f_pointer, c_loc
    use iso_fortran_env, only: int8, int32, int64
    use fortgfx_list
    use fortgfx_rows, only: row_fill, row_pairs, row_texels, row_copy, over, mixed, &
        colour_pixel, tint_t
    implicit none
    private
    public :: gfx_cpu_t, cpu_render, cpu_texture_create, cpu_texture_update, &
        cpu_texture_share, cpu_texture_release, cpu_layer_set, cpu_layer_release
    ! For fortgfx_card, which paints the same changes another way
    public :: cpu_find_changes, cpu_paint, cpu_work, texels_of, areas_of, TILE
    public :: cpu_paint_strip

    type :: cpu_texture_t
        integer :: width = 0, height = 0
        integer(c_int32_t), allocatable :: own(:, :) ! texels as one number each, from the first update on
        integer(c_int32_t), pointer, contiguous :: texels(:, :) => null() ! of somebody else, see cpu_texture_share
        integer(int64), allocatable :: version(:, :) ! of each tile of texels
        logical, allocatable :: opaque(:, :)         ! the same tiles
        integer(int64) :: newest = 0
    end type cpu_texture_t

    type :: cpu_layer_t
        integer :: count = 0
        integer(int64) :: version = 0
        real(c_float), allocatable :: shapes(:, :)
    end type cpu_layer_t

    type :: placed_t
        !! A layer where a list shows it. The boxes of its shapes are kept as
        !! long as shapes and view stay the same.
        integer :: layer = 0
        integer(int64) :: version = -1
        real(c_float) :: view(12) = 0
        integer, allocatable :: box(:, :) ! x0, x1, y0, y1 of each shape
        real :: cost = 0.0
    end type placed_t

    type :: seen_t
        !! A piece as the last list showed it, which the next one most often does
        !! again: the boxes of its pictures, and what they add to each tile.
        integer(int64) :: version = -1, newest = -1 ! of the piece and of its textures
        integer :: clip(4) = 0, area(4) = 0 ! area: x0, x1, y0, y1 inside clip and frame
        integer, allocatable :: box(:, :)   ! x0, x1, y0, y1 of each picture
        integer(int64), allocatable :: sums(:, :) ! from tile area(1) / TILE, area(3) / TILE on
        real, allocatable :: cost(:, :) ! see gfx_cpu_t
    end type seen_t

    type :: items_t
        !! What the list draws, in its order, each kind of number in an array of
        !! its own. An item is a shape, a layer, an upright picture, a piece or a triangle.
        integer :: count = 0
        integer, allocatable :: kind(:), batch(:), first(:) ! first: shape, place in idx, placed layer, or piece
        integer, allocatable :: box(:, :)                   ! x0, x1, y0, y1 inside clip and frame
    end type items_t

    type :: bins_t
        !! Items of each row of tiles, in their order: start(row) to start(row + 1) - 1.
        integer, allocatable :: start(:), item(:), part(:) ! part: shape of a layer, or picture of a piece
    end type bins_t

    type :: gfx_cpu_t
        integer :: width = 0, height = 0
        integer(int8), allocatable :: rgba(:, :, :) ! (4, width, height), the frame
        integer(int8), allocatable, private :: strip(:, :, :) ! see cpu_paint_strip
        type(cpu_texture_t), allocatable :: textures(:)
        type(cpu_layer_t), allocatable :: layers(:)
        !! What the last cpu_render changed: x, y, width, height of each part.
        integer :: nareas = 0
        integer, allocatable :: areas(:, :)
        integer(int64), private :: changes = 0 ! of textures and layers, never the same number twice
        integer(int64), allocatable, private :: sums(:, :), last_sums(:, :)
        type(c_ptr), private :: place = c_null_ptr ! of the frame that is painted
        integer, allocatable, private :: bottom(:, :) ! the item that covers the whole tile, 0: none
        logical, allocatable, private :: changed(:, :)
        real, allocatable, private :: cost(:, :) ! nanoseconds of what is seen in each tile, see cpu_work
        type(items_t), private :: items
        type(placed_t), allocatable, private :: placed(:)
        integer, private :: nplaced = 0
        type(seen_t), allocatable, private :: seen(:) ! the pieces
        type(bins_t), private :: bins
    end type gfx_cpu_t

    ! Pixels of a tile in both directions. Each row of tiles is drawn by one
    ! thread, all batches in order.
    integer, parameter :: TILE = 32
    ! Nanoseconds of an item and of each of its pixels, measured with one core
    ! of a Ryzen 9 5950X. Only for the choice between CPU and GPU.
    real, parameter :: NS_ITEM = 20.0, NS_COPY = 0.13, NS_BOX = 0.8, NS_CURVE = 2.0, NS_MIXED = 3.0
    integer, parameter :: NOTHING(4) = [1, 0, 1, 0] ! an area without pixels
    integer, parameter :: UPRIGHT = 4 ! kind of an item: a picture of two triangles
    integer(int64), parameter :: COVERED = 1 ! first sum of a tile below which nothing is seen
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
        integer(c_int32_t), pointer, contiguous :: new(:, :) ! a texel as one number
        logical :: changed(size(rgba, 2) / TILE + 2)
        integer :: tx, ty, x0, x1, y0, y1, row
        if (size(rgba, 2) == 0 .or. size(rgba, 3) == 0) return
        r%changes = r%changes + 1
        associate (t => r%textures(id))
            nullify (t%texels)
            if (.not. allocated(t%own)) allocate (t%own(t%width, t%height), source=0_c_int32_t)
            call c_f_pointer(c_loc(rgba), new, [size(rgba, 2), size(rgba, 3)])
            do ty = y / TILE, (y + size(rgba, 3) - 1) / TILE
                y0 = max(y, ty * TILE)
                y1 = min(y + size(rgba, 3), (ty + 1) * TILE) - 1
                changed = .false.
                do row = y0, y1
                    do tx = x / TILE, (x + size(rgba, 2) - 1) / TILE
                        x0 = max(x, tx * TILE)
                        x1 = min(x + size(rgba, 2), (tx + 1) * TILE) - 1
                        if (is_same(x1 - x0 + 1, t%own(x0 + 1:x1 + 1, row + 1), &
                            new(x0 - x + 1:x1 - x + 1, row - y + 1))) cycle
                        t%own(x0 + 1:x1 + 1, row + 1) = new(x0 - x + 1:x1 - x + 1, row - y + 1)
                        changed(tx - x / TILE + 1) = .true.
                    end do
                end do
                do tx = x / TILE, (x + size(rgba, 2) - 1) / TILE
                    if (.not. changed(tx - x / TILE + 1)) cycle
                    call note_tile(t, t%own, tx, ty, r%changes)
                end do
            end do
        end associate
    end subroutine cpu_texture_update

    subroutine cpu_texture_share(r, id, texels, areas, is_opaque)
        !! The texture shows these texels, R, G, B, A in memory, without a copy.
        !! They stay where they are and as they are until the last picture with
        !! them is painted. Only the areas (x, y from 0, width, height) differ
        !! from what the texture showed before. is_opaque: the texels cover what
        !! is below them, whatever their A is. To find that out costs a look at each.
        type(gfx_cpu_t), intent(inout) :: r
        integer, intent(in) :: id
        integer(c_int32_t), intent(in), contiguous, target :: texels(:, :)
        integer, intent(in) :: areas(:, :)
        logical, intent(in), optional :: is_opaque
        integer :: k, tx, ty
        logical :: is_known
        is_known = .false.
        if (present(is_opaque)) is_known = is_opaque
        r%changes = r%changes + 1
        associate (t => r%textures(id))
            if (size(texels, 1) /= t%width .or. size(texels, 2) /= t%height) return
            if (allocated(t%own)) deallocate (t%own)
            t%texels => texels
            do k = 1, size(areas, 2)
                if (areas(3, k) <= 0 .or. areas(4, k) <= 0) cycle
                do ty = max(0, areas(2, k)) / TILE, (min(t%height, areas(2, k) + areas(4, k)) - 1) / TILE
                    do tx = max(0, areas(1, k)) / TILE, (min(t%width, areas(1, k) + areas(3, k)) - 1) / TILE
                        if (is_known) then
                            t%version(tx + 1, ty + 1) = r%changes
                            t%opaque(tx + 1, ty + 1) = .true.
                        else
                            call note_tile(t, texels, tx, ty, r%changes)
                        end if
                        t%newest = r%changes
                    end do
                end do
            end do
        end associate
    end subroutine cpu_texture_share

    pure subroutine note_tile(t, texels, tx, ty, version)
        !! This tile of the texture (from 0) is new.
        type(cpu_texture_t), intent(inout) :: t
        integer(c_int32_t), intent(in) :: texels(:, :)
        integer, intent(in) :: tx, ty
        integer(int64), intent(in) :: version
        t%version(tx + 1, ty + 1) = version
        t%newest = version
        t%opaque(tx + 1, ty + 1) = all(shiftr(texels(tx * TILE + 1:min(t%width, (tx + 1) * TILE), &
            ty * TILE + 1:min(t%height, (ty + 1) * TILE)), 24) == 255)
    end subroutine note_tile

    subroutine texels_of(t, texels)
        !! null: it has none yet, and is transparent.
        type(cpu_texture_t), intent(in), target :: t
        integer(c_int32_t), intent(out), pointer, contiguous :: texels(:, :)
        texels => t%texels
        if (allocated(t%own)) texels => t%own
    end subroutine texels_of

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
        nullify (r%textures(id)%texels)
        if (allocated(r%textures(id)%own)) deallocate (r%textures(id)%own)
        if (allocated(r%textures(id)%version)) deallocate (r%textures(id)%version, r%textures(id)%opaque)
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
        type(gfx_cpu_t), intent(inout), target :: r
        type(gfx_list_t), intent(in) :: list
        logical :: is_new
        is_new = .not. allocated(r%rgba)
        if (.not. is_new) is_new = size(r%rgba, 2) /= list%width .or. size(r%rgba, 3) /= list%height
        if (is_new) then
            if (allocated(r%rgba)) deallocate (r%rgba)
            allocate (r%rgba(4, list%width, list%height))
        end if
        call cpu_find_changes(r, list, is_new)
        if (r%nareas > 0) call cpu_paint(r, list, c_loc(r%rgba))
    end subroutine cpu_render

    subroutine cpu_find_changes(r, list, is_new)
        !! What differs from the last list, in r%areas. is_new: all of it.
        type(gfx_cpu_t), intent(inout) :: r
        type(gfx_list_t), intent(in) :: list
        logical, intent(in) :: is_new
        logical :: is_other_size
        is_other_size = r%width /= list%width .or. r%height /= list%height .or. .not. allocated(r%sums)
        if (is_other_size) call set_size(r, list%width, list%height)
        call sum_list(r, list)
        r%changed = is_new .or. is_other_size .or. r%sums /= r%last_sums
        r%last_sums = r%sums
        call areas_of(r%changed, r%width, r%height, r%areas, r%nareas)
    end subroutine cpu_find_changes

    subroutine cpu_paint(r, list, place)
        !! Paints what cpu_find_changes found into the frame at this place.
        type(gfx_cpu_t), intent(inout) :: r
        type(gfx_list_t), intent(in) :: list
        type(c_ptr), intent(in) :: place
        integer :: ty
        r%place = place
        call fill_bins(r, list)
        ! Rows of tiles own disjoint pixels, so they are drawn in parallel and
        ! each pixel still receives its fragments in list order.
        !$omp parallel do schedule(dynamic)
        do ty = 1, size(r%changed, 2)
            call render_row(r, list, ty)
        end do
        !$omp end parallel do
    end subroutine cpu_paint

    subroutine cpu_paint_strip(r, list, row, strip)
        !! As cpu_paint, but only the changed tiles of this row of tiles, and the
        !! strip is of no use after the next call: who shows it at once finds it
        !! in the cache and needs no memory for a frame. The first row is 1, and
        !! the rows come in their order.
        type(gfx_cpu_t), intent(inout), target :: r
        type(gfx_list_t), intent(in) :: list
        integer, intent(in) :: row
        integer(int8), pointer, contiguous, intent(out) :: strip(:, :, :) ! (4, width, TILE)
        if (row == 1) call fill_bins(r, list)
        if (allocated(r%strip)) then
            if (size(r%strip, 2) /= r%width) deallocate (r%strip)
        end if
        if (.not. allocated(r%strip)) allocate (r%strip(4, r%width, TILE))
        strip => r%strip
        ! Painting counts from the first line of the frame
        r%place = transfer(transfer(c_loc(r%strip), 0_int64) - 4_int64 * r%width * TILE * (row - 1), r%place)
        call render_row(r, list, row)
    end subroutine cpu_paint_strip

    pure real function cpu_work(r) result(ns)
        !! About the time that cpu_paint takes on one core of a desktop
        !! computer, in nanoseconds.
        type(gfx_cpu_t), intent(in) :: r
        ns = sum(r%cost, mask=r%changed)
    end function cpu_work

    subroutine set_size(r, width, height)
        type(gfx_cpu_t), intent(inout) :: r
        integer, intent(in) :: width, height
        integer :: columns, rows
        if (allocated(r%sums)) deallocate (r%sums, r%last_sums, r%bottom, r%changed, r%cost)
        if (allocated(r%seen)) deallocate (r%seen)
        r%width = width
        r%height = height
        columns = (width - 1) / TILE + 1
        rows = (height - 1) / TILE + 1
        allocate (r%sums(columns, rows), r%last_sums(columns, rows), source=0_int64)
        allocate (r%bottom(columns, rows), source=0)
        allocate (r%cost(columns, rows), source=0.0)
        allocate (r%changed(columns, rows), source=.true.)
    end subroutine set_size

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

    subroutine areas_of(marks, width, height, areas, n)
        !! The marked tiles of something of this size as n areas: x, y, width, height.
        logical, intent(in) :: marks(:, :)
        integer, intent(in) :: width, height
        integer, allocatable, intent(inout) :: areas(:, :)
        integer, intent(out) :: n
        integer :: ty, first, last, k, a(4)
        n = 0
        if (.not. allocated(areas)) allocate (areas(4, 32))
        do ty = 1, size(marks, 2)
            last = 0
            rows: do
                call next_run(marks(:, ty), first, last)
                if (first == 0) exit
                a = [(first - 1) * TILE, (ty - 1) * TILE, 0, 0]
                a(3) = min(width, last * TILE) - a(1)
                a(4) = min(height, ty * TILE) - a(2)
                ! The same columns as in the row above make one area.
                do k = 1, n
                    if (areas(1, k) == a(1) .and. areas(3, k) == a(3) .and. areas(2, k) + areas(4, k) == a(2)) then
                        areas(4, k) = areas(4, k) + a(4)
                        cycle rows
                    end if
                end do
                if (n == size(areas, 2)) call double_boxes(areas)
                n = n + 1
                areas(:, n) = a
            end do rows
        end do
    end subroutine areas_of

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
        integer(int64) :: two
        integer :: k
        do k = 1, size(v) - 1, 2
            two = ishft(int(transfer(v(k), 0_c_int32_t), int64), 32)
            call add(total, ieor(two, int(transfer(v(k + 1), 0_c_int32_t), int64)))
        end do
        if (mod(size(v), 2) == 1) call add(total, int(transfer(v(size(v)), 0_c_int32_t), int64))
    end subroutine add_reals

    subroutine sum_list(r, list)
        !! Notes the items of the list, and for each tile the sum of those that
        !! can be seen there.
        type(gfx_cpu_t), intent(inout) :: r
        type(gfx_list_t), intent(in) :: list
        integer :: b, k, area(4)
        integer(int64) :: start, own
        r%items%count = 0
        r%cost = NS_COPY * TILE**2
        r%nplaced = 0
        r%bottom = 0
        start = 0
        call add_reals(start, list%clear)
        r%sums = start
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
                        call add_item(r%items, GFX_SHAPES, b, k, area)
                        call add_to_tiles(r, area, opaque_part(list%shapes(:, k), area), bt%clip, own, &
                            shape_cost(list%shapes(:, k), area))
                    end do
                case (GFX_LAYER)
                    if (.not. allocated(r%layers)) cycle
                    if (bt%layer > size(r%layers)) cycle
                    if (r%layers(bt%layer)%count == 0) cycle
                    own = bt%kind
                    call add_reals(own, bt%view)
                    call add(own, int(bt%count, int64))
                    call add(own, r%layers(bt%layer)%version)
                    area = [0, r%width - 1, 0, r%height - 1]
                    call keep_inside(area, r, bt%clip)
                    if (area(1) > area(2) .or. area(3) > area(4)) cycle
                    call place_layer(r, bt%layer, bt%view)
                    call add_item(r%items, GFX_LAYER, b, r%nplaced, area)
                    call add_to_tiles(r, area, NOTHING, bt%clip, own, r%placed(r%nplaced)%cost)
                case (GFX_PIECE)
                    call sum_piece(r, list, b)
                case (GFX_TEXTURED)
                    call sum_pictures(r, list, b)
                end select
            end associate
        end do
    end subroutine sum_list

    subroutine add_item(items, kind, batch, first, box)
        type(items_t), intent(inout) :: items
        integer, intent(in) :: kind, batch, first, box(4)
        integer :: n
        if (.not. allocated(items%kind)) allocate (items%kind(256), items%batch(256), items%first(256), &
            items%box(4, 256))
        n = items%count + 1
        if (n > size(items%kind)) then
            call double(items%kind)
            call double(items%batch)
            call double(items%first)
            call double_boxes(items%box)
        end if
        items%count = n
        items%kind(n) = kind
        items%batch(n) = batch
        items%first(n) = first
        items%box(:, n) = box
    end subroutine add_item

    pure subroutine double(list)
        integer, allocatable, intent(inout) :: list(:)
        integer, allocatable :: larger(:)
        allocate (larger(2 * size(list)))
        larger(1:size(list)) = list
        call move_alloc(larger, list)
    end subroutine double

    pure subroutine double_boxes(list)
        integer, allocatable, intent(inout) :: list(:, :)
        integer, allocatable :: larger(:, :)
        allocate (larger(4, 2 * size(list, 2)))
        larger(:, 1:size(list, 2)) = list
        call move_alloc(larger, list)
    end subroutine double_boxes

    subroutine place_layer(r, id, view)
        type(gfx_cpu_t), intent(inout) :: r
        integer, intent(in) :: id
        real(c_float), intent(in) :: view(12)
        type(placed_t), allocatable :: more(:)
        integer :: k
        if (.not. allocated(r%placed)) allocate (r%placed(4))
        if (r%nplaced == size(r%placed)) then
            allocate (more(2 * r%nplaced))
            more(1:r%nplaced) = r%placed
            call move_alloc(more, r%placed)
        end if
        r%nplaced = r%nplaced + 1
        associate (p => r%placed(r%nplaced), layer => r%layers(id))
            if (p%layer == id .and. p%version == layer%version .and. all(p%view == view)) return
            if (allocated(p%box)) then
                if (size(p%box, 2) /= layer%count) deallocate (p%box)
            end if
            if (.not. allocated(p%box)) allocate (p%box(4, layer%count))
            p%cost = 0.0
            do k = 1, layer%count
                p%box(:, k) = shape_area(layer%shapes(:, k), view)
                p%cost = p%cost + shape_cost(layer%shapes(:, k), p%box(:, k))
            end do
            p%layer = id
            p%version = layer%version
            p%view = view
        end associate
    end subroutine place_layer

    pure real function shape_cost(s, area) result(ns)
        real(c_float), intent(in) :: s(16)
        integer, intent(in) :: area(4)
        ns = NS_CURVE
        if (nint(s(15)) == GFX_RECT) ns = NS_BOX
        ns = NS_ITEM + ns * pixels_in(area)
    end function shape_cost

    pure real function pixels_in(area)
        integer, intent(in) :: area(4)
        pixels_in = real(area(2) - area(1) + 1) * real(area(4) - area(3) + 1)
    end function pixels_in

    pure function opaque_part(s, area) result(part)
        !! A rectangle of pixels that the shape covers wholly, in the area.
        real(c_float), intent(in) :: s(16)
        integer, intent(in) :: area(4)
        integer :: part(4)
        real :: inset
        part = NOTHING
        if (nint(s(15)) /= GFX_RECT .or. s(8) < 1.0 .or. s(16) > 0.5) return
        inset = 0.0
        ! 0.3 of the radius: the corner of a square inside a circle, 1 - sqrt(1/2).
        if (s(13) > 0.0 .or. s(14) > 0.0) inset = max(s(13), 0.0) * 0.3 + max(s(14), 0.0) + 1.0
        part = pixels_between(s(1:2) + inset, s(1:2) + s(3:4) - inset)
        part = [max(part(1), area(1)), min(part(2), area(2)), max(part(3), area(3)), min(part(4), area(4))]
    end function opaque_part

    pure function whole_tiles(p0, p1, n) result(tiles)
        !! First and last tile (from 0) that lie wholly in the pixels p0 to p1 of n.
        integer, intent(in) :: p0, p1, n
        integer :: tiles(2)
        tiles(1) = (p0 + TILE - 1) / TILE
        tiles(2) = (p1 + 1) / TILE - 1
        if (p1 == n - 1) tiles(2) = p1 / TILE
    end function whole_tiles

    subroutine add_to_tiles(r, area, opaque, clip, own, ns)
        !! Adds the newest item. What an opaque item covers wholly no longer
        !! counts there.
        type(gfx_cpu_t), intent(inout) :: r
        integer, intent(in) :: area(4), opaque(4), clip(4)
        integer(int64), intent(in) :: own
        real, intent(in) :: ns ! all of it takes
        integer :: tx, ty, x0, x1, y0, y1, columns(2), rows(2)
        x0 = area(1) / TILE
        x1 = area(2) / TILE
        y0 = area(3) / TILE
        y1 = area(4) / TILE
        if (opaque(1) <= opaque(2) .and. opaque(3) <= opaque(4)) then
            columns = whole_tiles(opaque(1), opaque(2), r%width)
            rows = whole_tiles(opaque(3), opaque(4), r%height)
            do ty = max(rows(1), y0), min(rows(2), y1)
                do tx = max(columns(1), x0), min(columns(2), x1)
                    call cover_tile(r, tx, ty)
                end do
            end do
        end if
        do ty = y0, y1
            do tx = x0, x1
                call add(r%sums(tx + 1, ty + 1), own)
                r%cost(tx + 1, ty + 1) = r%cost(tx + 1, ty + 1) + ns / real((x1 - x0 + 1) * (y1 - y0 + 1))
            end do
        end do
        call add_edges(r, area, clip)
    end subroutine add_to_tiles

    subroutine add_edges(r, area, clip)
        !! The clip counts in the tiles that its edges cross.
        type(gfx_cpu_t), intent(inout) :: r
        integer, intent(in) :: area(4), clip(4)
        integer :: tx, ty, x0, x1, y0, y1, columns(2), rows(2)
        x0 = area(1) / TILE
        x1 = area(2) / TILE
        y0 = area(3) / TILE
        y1 = area(4) / TILE
        columns = whole_tiles(max(clip(1), 0), min(clip(1) + clip(3), r%width) - 1, r%width)
        rows = whole_tiles(max(clip(2), 0), min(clip(2) + clip(4), r%height) - 1, r%height)
        if (x0 >= columns(1) .and. x1 <= columns(2) .and. y0 >= rows(1) .and. y1 <= rows(2)) return
        do ty = y0, y1
            do tx = x0, x1
                if (tx >= columns(1) .and. tx <= columns(2) .and. ty >= rows(1) .and. ty <= rows(2)) cycle
                call add_clip(r%sums(tx + 1, ty + 1), clip, tx, ty)
            end do
        end do
    end subroutine add_edges

    subroutine cover_tile(r, tx, ty)
        type(gfx_cpu_t), intent(inout) :: r
        integer, intent(in) :: tx, ty
        r%sums(tx + 1, ty + 1) = COVERED
        r%cost(tx + 1, ty + 1) = 0.0
        r%bottom(tx + 1, ty + 1) = r%items%count
    end subroutine cover_tile

    subroutine add_clip(total, clip, tx, ty)
        integer(int64), intent(inout) :: total
        integer, intent(in) :: clip(4), tx, ty
        call add(total, int(max(0, clip(1) - tx * TILE), int64))
        call add(total, int(max(0, clip(2) - ty * TILE), int64))
        call add(total, int(min(TILE, clip(1) + clip(3) - tx * TILE), int64))
        call add(total, int(min(TILE, clip(2) + clip(4) - ty * TILE), int64))
    end subroutine add_clip

    subroutine sum_pictures(r, list, b)
        type(gfx_cpu_t), intent(inout) :: r
        type(gfx_list_t), intent(in) :: list
        integer, intent(in) :: b
        integer(int64) :: start, own
        integer :: k, c, area(4)
        real(c_float) :: box(4), uv(4)
        associate (bt => list%batches(b))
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
                        area = pixels_between(box(1:2), box(3:4))
                        call keep_inside(area, r, bt%clip)
                        if (area(1) <= area(2) .and. area(3) <= area(4)) then
                            call add_reals(own, box)
                            call add_reals(own, uv)
                            call add_reals(own, list%verts(5:8, list%idx(k) + 1))
                            call add_item(r%items, UPRIGHT, b, k, area)
                            if (area(2) - area(1) < TILE .and. area(4) - area(3) < TILE) then
                                call add_small_picture(r, bt%texture, area, bt%clip, own, box, uv)
                            else
                                call add_picture(r, bt%texture, area, bt%clip, own, box, uv, &
                                    all(list%verts(5:8, list%idx(k) + 1) >= 1.0))
                            end if
                        end if
                        k = k + 6
                        cycle
                    end if
                end if
                area = triangle_area(list, list%idx(k:k + 2))
                call keep_inside(area, r, bt%clip)
                if (area(1) <= area(2) .and. area(3) <= area(4)) then
                    do c = k, k + 2
                        call add_reals(own, list%verts(:, list%idx(c) + 1))
                    end do
                    call add(own, r%textures(bt%texture)%newest)
                    call add_item(r%items, GFX_TEXTURED, b, k, area)
                    call add_to_tiles(r, area, NOTHING, bt%clip, own, NS_ITEM + NS_MIXED * pixels_in(area))
                end if
                k = k + 3
            end do
        end associate
    end subroutine sum_pictures

    subroutine sum_piece(r, list, b)
        type(gfx_cpu_t), intent(inout) :: r
        type(gfx_list_t), intent(in) :: list
        integer, intent(in) :: b
        type(seen_t), allocatable :: more(:)
        integer :: id, tx, ty, x0, y0, n
        integer(int64) :: newest
        if (.not. allocated(r%textures)) return
        id = list%batches(b)%layer
        n = 0
        if (allocated(r%seen)) n = size(r%seen)
        if (id > n) then
            allocate (more(max(id, 2 * n)))
            if (n > 0) more(1:n) = r%seen
            call move_alloc(more, r%seen)
        end if
        associate (p => list%pieces(id), s => r%seen(id), clip => list%batches(b)%clip)
            newest = newest_of(r, p)
            if (s%version /= p%version .or. s%newest /= newest .or. any(s%clip /= clip)) then
                call look_at_piece(r, p, clip, s)
                s%version = p%version
                s%newest = newest
                s%clip = clip
            end if
            if (s%area(1) > s%area(2) .or. s%area(3) > s%area(4)) return
            call add_item(r%items, GFX_PIECE, b, id, s%area)
            x0 = s%area(1) / TILE
            y0 = s%area(3) / TILE
            do ty = 1, size(s%sums, 2)
                do tx = 1, size(s%sums, 1)
                    if (s%sums(tx, ty) /= 0) call add(r%sums(x0 + tx, y0 + ty), s%sums(tx, ty))
                    r%cost(x0 + tx, y0 + ty) = r%cost(x0 + tx, y0 + ty) + s%cost(tx, ty)
                end do
            end do
            call add_edges(r, s%area, clip)
        end associate
    end subroutine sum_piece

    pure integer(int64) function newest_of(r, p) result(newest)
        !! The version of the texture that changed last.
        type(gfx_cpu_t), intent(in) :: r
        type(gfx_piece_t), intent(in) :: p
        integer :: k
        newest = 0
        do k = 1, p%count
            if (k > 1) then
                if (p%texture(k) == p%texture(k - 1)) cycle
            end if
            if (p%texture(k) > size(r%textures)) cycle
            newest = max(newest, r%textures(p%texture(k))%newest)
        end do
    end function newest_of

    subroutine look_at_piece(r, p, clip, s)
        type(gfx_cpu_t), intent(in) :: r
        type(gfx_piece_t), intent(in) :: p
        integer, intent(in) :: clip(4)
        type(seen_t), intent(inout) :: s
        integer :: k, a, b, tx, ty, area(4), columns(2), rows(2)
        integer(int64) :: total
        real :: ns
        if (allocated(s%box)) then
            if (size(s%box, 2) < p%count) deallocate (s%box)
        end if
        if (.not. allocated(s%box)) allocate (s%box(4, p%count + p%count / 4))
        s%area = NOTHING
        do k = 1, p%count
            s%box(:, k) = pixels_between(p%box(1:2, k), p%box(3:4, k))
            if (.not. is_drawn(k)) s%box(:, k) = NOTHING
            if (s%box(1, k) > s%box(2, k) .or. s%box(3, k) > s%box(4, k)) cycle
            if (s%area(1) > s%area(2)) s%area = s%box(:, k)
            s%area(1) = min(s%area(1), s%box(1, k))
            s%area(2) = max(s%area(2), s%box(2, k))
            s%area(3) = min(s%area(3), s%box(3, k))
            s%area(4) = max(s%area(4), s%box(4, k))
        end do
        call keep_inside(s%area, r, clip)
        if (s%area(1) > s%area(2) .or. s%area(3) > s%area(4)) return
        if (allocated(s%sums)) deallocate (s%sums, s%cost)
        allocate (s%sums(s%area(2) / TILE - s%area(1) / TILE + 1, s%area(4) / TILE - s%area(3) / TILE + 1), &
            source=0_int64)
        allocate (s%cost(size(s%sums, 1), size(s%sums, 2)), source=0.0)
        do k = 1, p%count
            area = s%box(:, k)
            call keep_inside(area, r, clip)
            if (area(1) > area(2) .or. area(3) > area(4)) cycle
            associate (t => r%textures(p%texture(k)))
                ns = NS_ITEM + NS_MIXED * pixels_in(area)
                total = p%texture(k)
                call add_reals(total, p%box(:, k))
                call add_reals(total, p%uv(:, k))
                call add_reals(total, p%colour(:, k))
                columns = texel_tiles(area(1), area(2), p%box(1, k), p%box(3, k), p%uv(1, k), p%uv(3, k), t%width)
                rows = texel_tiles(area(3), area(4), p%box(2, k), p%box(4, k), p%uv(2, k), p%uv(4, k), t%height)
                do b = rows(1), rows(2)
                    do a = columns(1), columns(2)
                        call add(total, t%version(a, b))
                    end do
                end do
            end associate
            ns = ns / real((area(2) / TILE - area(1) / TILE + 1) * (area(4) / TILE - area(3) / TILE + 1))
            do ty = area(3) / TILE - s%area(3) / TILE + 1, area(4) / TILE - s%area(3) / TILE + 1
                do tx = area(1) / TILE - s%area(1) / TILE + 1, area(2) / TILE - s%area(1) / TILE + 1
                    call add(s%sums(tx, ty), total)
                    s%cost(tx, ty) = s%cost(tx, ty) + ns
                end do
            end do
        end do
    contains
        pure logical function is_drawn(k)
            integer, intent(in) :: k
            is_drawn = p%texture(k) >= 1 .and. p%texture(k) <= size(r%textures)
            if (is_drawn) is_drawn = r%textures(p%texture(k))%width > 0
        end function is_drawn
    end subroutine look_at_piece

    subroutine add_small_picture(r, id, area, clip, own, box, uv)
        !! A letter or an icon, in four tiles at most: each counts all its texels.
        type(gfx_cpu_t), intent(inout) :: r
        integer, intent(in) :: id, area(4), clip(4)
        integer(int64), intent(in) :: own
        real(c_float), intent(in) :: box(4), uv(4)
        integer :: tx, ty, a, b, columns(2), rows(2)
        integer(int64) :: total
        real :: ns
        total = own
        associate (t => r%textures(id))
            columns = texel_tiles(area(1), area(2), box(1), box(3), uv(1), uv(3), t%width)
            rows = texel_tiles(area(3), area(4), box(2), box(4), uv(2), uv(4), t%height)
            do b = rows(1), rows(2)
                do a = columns(1), columns(2)
                    call add(total, t%version(a, b))
                end do
            end do
        end associate
        ns = (NS_ITEM + NS_MIXED * pixels_in(area)) / real((area(2) / TILE - area(1) / TILE + 1) * &
            (area(4) / TILE - area(3) / TILE + 1))
        do ty = area(3) / TILE + 1, area(4) / TILE + 1
            do tx = area(1) / TILE + 1, area(2) / TILE + 1
                call add(r%sums(tx, ty), total)
                r%cost(tx, ty) = r%cost(tx, ty) + ns
            end do
        end do
        if (area(1) == clip(1) .or. area(2) == clip(1) + clip(3) - 1 .or. area(3) == clip(2) .or. &
            area(4) == clip(2) + clip(4) - 1) call add_edges(r, area, clip)
    end subroutine add_small_picture

    subroutine add_picture(r, id, area, clip, own, box, uv, is_plain)
        !! For each tile the versions of the texels that it shows.
        type(gfx_cpu_t), intent(inout) :: r
        integer, intent(in) :: id, area(4), clip(4)
        integer(int64), intent(in) :: own
        real(c_float), intent(in) :: box(4), uv(4)
        logical, intent(in) :: is_plain ! no tint
        integer :: tx, ty, a, b, rows(2), inner_columns(2), inner_rows(2)
        integer :: columns(2, area(1) / TILE:area(2) / TILE)
        integer(int64) :: total
        real :: ns
        do tx = area(1) / TILE, area(2) / TILE
            columns(:, tx) = texel_tiles(max(area(1), tx * TILE), min(area(2), (tx + 1) * TILE - 1), &
                box(1), box(3), uv(1), uv(3), r%textures(id)%width)
        end do
        inner_columns = whole_tiles(area(1), area(2), r%width)
        inner_rows = whole_tiles(area(3), area(4), r%height)
        do ty = area(3) / TILE, area(4) / TILE
            rows = texel_tiles(max(area(3), ty * TILE), min(area(4), (ty + 1) * TILE - 1), &
                box(2), box(4), uv(2), uv(4), r%textures(id)%height)
            do tx = area(1) / TILE, area(2) / TILE
                ns = NS_MIXED
                if (is_plain .and. tx >= inner_columns(1) .and. tx <= inner_columns(2) .and. &
                    ty >= inner_rows(1) .and. ty <= inner_rows(2)) then
                    if (all(r%textures(id)%opaque(columns(1, tx):columns(2, tx), rows(1):rows(2)))) then
                        call cover_tile(r, tx, ty)
                        ns = NS_COPY
                    end if
                end if
                r%cost(tx + 1, ty + 1) = r%cost(tx + 1, ty + 1) + ns * TILE**2
                total = r%sums(tx + 1, ty + 1)
                call add(total, own)
                do b = rows(1), rows(2)
                    do a = columns(1, tx), columns(2, tx)
                        call add(total, r%textures(id)%version(a, b))
                    end do
                end do
                r%sums(tx + 1, ty + 1) = total
            end do
        end do
        call add_edges(r, area, clip)
    end subroutine add_picture

    ! --- rows of tiles ---------------------------------------------------------------

    subroutine fill_bins(r, list)
        !! Sorts the items into the rows of tiles that are painted: once to
        !! count them, once to note them.
        type(gfx_cpu_t), intent(inout) :: r
        type(gfx_list_t), intent(in) :: list
        integer :: lowest(size(r%changed, 2)), next(size(r%changed, 2)), row, total
        do row = 1, size(lowest)
            lowest(row) = huge(1) ! nothing to paint
            if (any(r%changed(:, row))) lowest(row) = minval(r%bottom(:, row), mask=r%changed(:, row))
        end do
        if (.not. allocated(r%bins%start)) allocate (r%bins%start(size(lowest) + 1))
        if (size(r%bins%start) /= size(lowest) + 1) then
            deallocate (r%bins%start)
            allocate (r%bins%start(size(lowest) + 1))
        end if
        next = 0
        call sort_items(r, list, lowest, next, .false.)
        r%bins%start(1) = 1
        do row = 1, size(lowest)
            r%bins%start(row + 1) = r%bins%start(row) + next(row)
            next(row) = r%bins%start(row)
        end do
        total = r%bins%start(size(lowest) + 1) - 1
        if (allocated(r%bins%item)) then
            if (size(r%bins%item) < total) deallocate (r%bins%item, r%bins%part)
        end if
        if (.not. allocated(r%bins%item)) allocate (r%bins%item(2 * total + 64), r%bins%part(2 * total + 64))
        call sort_items(r, list, lowest, next, .true.)
    end subroutine fill_bins

    subroutine sort_items(r, list, lowest, next, is_noted)
        type(gfx_cpu_t), intent(inout) :: r
        type(gfx_list_t), intent(in) :: list
        integer, intent(in) :: lowest(:)
        integer, intent(inout) :: next(:) ! of each row: number of items, or place of the next one
        logical, intent(in) :: is_noted
        integer :: i, id
        do i = 1, r%items%count
            id = r%items%first(i)
            select case (r%items%kind(i))
            case (GFX_LAYER)
                call sort_parts(r%placed(id)%box, size(r%placed(id)%box, 2))
            case (GFX_PIECE)
                if (all(lowest(r%items%box(3, i) / TILE + 1:r%items%box(4, i) / TILE + 1) > i)) cycle
                call sort_parts(r%seen(id)%box, list%batches(r%items%batch(i))%count)
            case default
                call sort_item(r%bins, i, 0, r%items%box(3, i), r%items%box(4, i), lowest, next, is_noted)
            end select
        end do
    contains
        subroutine sort_parts(boxes, n)
            integer, intent(in) :: boxes(:, :), n
            integer :: k
            associate (box => r%items%box(:, i))
                do k = 1, n
                    if (boxes(1, k) > box(2) .or. boxes(2, k) < box(1)) cycle
                    call sort_item(r%bins, i, k, max(boxes(3, k), box(3)), min(boxes(4, k), box(4)), &
                        lowest, next, is_noted)
                end do
            end associate
        end subroutine sort_parts
    end subroutine sort_items

    subroutine sort_item(bins, i, k, y0, y1, lowest, next, is_noted)
        type(bins_t), intent(inout) :: bins
        integer, intent(in) :: i, k, y0, y1, lowest(:)
        integer, intent(inout) :: next(:)
        logical, intent(in) :: is_noted
        integer :: row
        if (y0 > y1) return
        do row = y0 / TILE + 1, y1 / TILE + 1
            if (i < lowest(row)) cycle
            if (is_noted) then
                bins%item(next(row)) = i
                bins%part(next(row)) = k
            end if
            next(row) = next(row) + 1
        end do
    end subroutine sort_item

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

    subroutine render_row(r, list, ty)
        !! Neighbouring changed tiles that begin with the same item together.
        type(gfx_cpu_t), intent(inout) :: r
        type(gfx_list_t), intent(in) :: list
        integer, intent(in) :: ty
        integer :: first, last
        last = 0
        do
            first = last + 1
            do while (first <= size(r%changed, 1))
                if (r%changed(first, ty)) exit
                first = first + 1
            end do
            if (first > size(r%changed, 1)) return
            last = first
            do while (last < size(r%changed, 1))
                if (.not. r%changed(last + 1, ty) .or. r%bottom(last + 1, ty) /= r%bottom(first, ty)) exit
                last = last + 1
            end do
            call render_part(r, list, ty, r%bottom(first, ty), [(first - 1) * TILE, &
                min(r%width, last * TILE) - 1, (ty - 1) * TILE, min(r%height, ty * TILE) - 1])
        end do
    end subroutine render_row

    subroutine render_part(r, list, row, bottom, part)
        !! The items of a row of tiles from `bottom` on, drawn into this part only.
        type(gfx_cpu_t), intent(inout) :: r
        type(gfx_list_t), intent(in) :: list
        integer, intent(in) :: row, bottom, part(4)
        integer :: i, j, k, id, area(4)
        real(c_float) :: box(4), uv(4)
        if (bottom == 0) call fill_area(r, colour_pixel(real(list%clear)), part(1), part(2), part(3), part(4))
        do j = r%bins%start(row), r%bins%start(row + 1) - 1
            i = r%bins%item(j)
            if (i < bottom) cycle
            area(1) = max(r%items%box(1, i), part(1))
            area(2) = min(r%items%box(2, i), part(2))
            if (area(1) > area(2)) cycle
            area(3) = max(r%items%box(3, i), part(3))
            area(4) = min(r%items%box(4, i), part(4))
            k = r%items%first(i)
            associate (bt => list%batches(r%items%batch(i)))
                select case (r%items%kind(i))
                case (GFX_SHAPES)
                    call draw_shape(r, list%shapes(:, k), area, bt%view)
                case (GFX_LAYER)
                    id = k
                    k = r%bins%part(j)
                    if (k > bt%count) cycle
                    associate (own => r%placed(id)%box(:, k))
                        area = [max(area(1), own(1)), min(area(2), own(2)), max(area(3), own(3)), min(area(4), own(4))]
                    end associate
                    if (area(1) <= area(2) .and. area(3) <= area(4)) &
                        call draw_shape(r, r%layers(bt%layer)%shapes(:, k), area, bt%view)
                case (GFX_PIECE)
                    id = k
                    k = r%bins%part(j)
                    associate (own => r%seen(id)%box(:, k), p => list%pieces(id))
                        area = [max(area(1), own(1)), min(area(2), own(2)), max(area(3), own(3)), min(area(4), own(4))]
                        if (area(1) <= area(2) .and. area(3) <= area(4)) call draw_picture(r, p%box(:, k), &
                            p%uv(:, k), p%colour(:, k), p%texture(k), .false., area)
                    end associate
                case (UPRIGHT)
                    if (is_upright(list, list%idx(k:k + 5), box, uv)) call draw_picture(r, box, uv, &
                        list%verts(5:8, list%idx(k) + 1), bt%texture, bt%linear, area)
                case (GFX_TEXTURED)
                    call draw_triangle(r, list, list%idx(k:k + 2), bt%texture, bt%linear, area)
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
        call c_f_pointer(r%place, frame, [r%width, r%height])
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
        call c_f_pointer(r%place, pixels, [r%width * r%height])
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
        call c_f_pointer(r%place, pairs, [r%width * r%height / 2])
        call row_pairs(b - a + 1, pairs(a:b), c)
    end subroutine paint_run

    subroutine draw_shape(r, s, area, view)
        !! shape.vert's quad and shape.frag's coverage.
        type(gfx_cpu_t), intent(inout) :: r
        real(c_float), intent(in) :: s(16), view(12)
        integer, intent(in) :: area(4)
        real :: ends(4), width
        integer(int32) :: fill
        select case (nint(s(15)))
        case (GFX_RECT)
            fill = colour_pixel(premul(s(5:8), 1.0))
            if (s(16) > 0.5) then
                call draw_checker(r, area, fill, colour_pixel(premul(s(9:12), 1.0)))
            else if (s(13) <= 0.0 .and. s(14) <= 0.0) then
                call fill_area(r, fill, area(1), area(2), area(3), area(4))
            else
                call draw_box(r, area, s(1:4), max(s(13), 0.0), max(s(14), 0.0), fill, &
                    colour_pixel(premul(s(9:12), 1.0)))
            end if
        case (GFX_LINE)
            ends = [view(5) * s(1:2) + view(6:7), view(5) * s(3:4) + view(6:7)]
            width = s(14)
            if (s(16) > 0.5) width = width * view(10)
            call draw_line(r, area, ends, 0.5 * width, s(5:8), s(9:12))
        case default
            call draw_disc(r, area, view(5) * s(1:2) + view(6:7), 0.5 * disc_size(s, view), &
                colour_pixel(premul(s(5:8), 1.0)))
        end select
    end subroutine draw_shape

    subroutine draw_checker(r, area, even, odd)
        type(gfx_cpu_t), intent(inout), target :: r
        integer, intent(in) :: area(4)
        integer(int32), intent(in) :: even, odd
        integer(int32), pointer, contiguous :: frame(:, :)
        integer :: x, y
        call c_f_pointer(r%place, frame, [r%width, r%height])
        do y = area(3), area(4)
            do x = area(1), area(2)
                frame(x + 1, y + 1) = over(merge(even, odd, mod(x + y, 2) == 0), frame(x + 1, y + 1))
            end do
        end do
    end subroutine draw_checker

    subroutine draw_box(r, area, box, corner, border, fill, stroke)
        !! A rectangle with round corners and a border. The colour of a pixel
        !! follows from its distance to the edge. Each row has a middle part of
        !! one colour. Rows between the corners are all alike, so the colours
        !! at their ends are computed once.
        type(gfx_cpu_t), intent(inout), target :: r
        integer, intent(in) :: area(4)
        real, intent(in) :: box(4), corner, border
        integer(int32), intent(in) :: fill, stroke
        integer(int32), pointer, contiguous :: frame(:, :)
        integer(int32) :: ends(area(2) - area(1) + 1), middle
        real :: half(2), centre(2), radius, deep, reach, dy
        integer :: y, m0, m1
        logical :: is_straight, is_known
        call c_f_pointer(r%place, frame, [r%width, r%height])
        half = 0.5 * box(3:4)
        centre = box(1:2) + half
        radius = min(corner, half(1), half(2))
        deep = min(radius - border - 0.5, 0.0) ! from here on inwards all is fill
        is_known = .false.
        m0 = 0
        m1 = -1
        middle = 0
        do y = area(3), area(4)
            ! Distances are counted from the centres of the corners.
            dy = abs(y + 0.5 - centre(2)) - half(2) + radius
            is_straight = dy <= deep
            if (.not. (is_straight .and. is_known)) then
                reach = min(dy, 0.0)
                if (is_straight) reach = deep
                reach = reach + half(1) - radius - ROUNDING
                m0 = max(ceiling(centre(1) - reach - 0.5), area(1))
                m1 = min(floor(centre(1) + reach - 0.5), area(2))
                if (reach < 0.0 .or. m0 > m1) then
                    m0 = area(2) + 1
                    m1 = area(2)
                end if
                middle = box_colour(-half(1) + radius, dy, radius, border, fill, stroke)
                call end_colours(area(1), m0 - 1)
                call end_colours(m1 + 1, area(2))
                is_known = is_straight
            end if
            call paint_ends(area(1), m0 - 1)
            call paint_run(r, middle, m0, m1, y)
            call paint_ends(m1 + 1, area(2))
        end do
    contains
        subroutine end_colours(from, to)
            integer, intent(in) :: from, to
            integer :: x
            do x = from, to
                ends(x - area(1) + 1) = box_colour(abs(x + 0.5 - centre(1)) - half(1) + radius, dy, &
                    radius, border, fill, stroke)
            end do
        end subroutine end_colours
        subroutine paint_ends(from, to)
            integer, intent(in) :: from, to
            integer :: x
            do x = from, to
                frame(x + 1, y + 1) = over(ends(x - area(1) + 1), frame(x + 1, y + 1))
            end do
        end subroutine paint_ends
    end subroutine draw_box

    pure integer(int32) function box_colour(dx, dy, radius, border, fill, stroke) result(c)
        real, intent(in) :: dx, dy, radius, border
        integer(int32), intent(in) :: fill, stroke
        real :: d
        if (dx > 0.0 .and. dy > 0.0) then
            d = sqrt(dx * dx + dy * dy) - radius
        else
            d = max(dx, dy) - radius
        end if
        if (border > 0.0) then
            c = mixed(fill, stroke, in_255ths(0.5 - d - border), in_255ths(0.5 - d))
        else
            c = mixed(fill, fill, in_255ths(0.5 - d), in_255ths(0.5 - d))
        end if
    end function box_colour

    pure integer function in_255ths(v) result(k)
        !! 0..1 as 0..255, rounded.
        real, intent(in) :: v
        k = int(max(0.0, min(1.0, v)) * 255.0 + 0.5)
    end function in_255ths

    subroutine draw_line(r, area, ends, half, first, second)
        !! A line with round ends and a colour that changes along it.
        type(gfx_cpu_t), intent(inout), target :: r
        integer, intent(in) :: area(4)
        real, intent(in) :: ends(4), half, first(4), second(4)
        integer(int32), pointer, contiguous :: frame(:, :)
        integer(int32) :: colour
        real :: ax, ay, px, py, t, d, square
        integer :: x, y, x0, x1
        logical :: is_uniform
        call c_f_pointer(r%place, frame, [r%width, r%height])
        ax = ends(3) - ends(1)
        ay = ends(4) - ends(2)
        square = max(ax * ax + ay * ay, 1e-6)
        is_uniform = all(first == second)
        colour = colour_pixel(premul(first, 1.0))
        do y = area(3), area(4)
            x0 = area(1)
            x1 = area(2)
            call line_row(ends, 2.0 * half, y, x0, x1)
            py = y + 0.5 - ends(2)
            do x = x0, x1
                px = x + 0.5 - ends(1)
                t = max(0.0, min(1.0, (px * ax + py * ay) / square))
                d = 0.5 + half - sqrt((px - t * ax)**2 + (py - t * ay)**2)
                if (d <= 0.0) cycle
                if (.not. is_uniform) colour = colour_pixel(premul(first + (second - first) * t, 1.0))
                frame(x + 1, y + 1) = over(mixed(colour, colour, in_255ths(d), in_255ths(d)), frame(x + 1, y + 1))
            end do
        end do
    end subroutine draw_line

    pure subroutine line_row(geo, width, y, x0, x1)
        !! Takes away the pixels of a row that are too far from the line.
        real, intent(in) :: geo(4), width
        integer, intent(in) :: y
        integer, intent(inout) :: x0, x1
        real :: ab(2), middle, reach
        ab = geo(3:4) - geo(1:2)
        if (abs(ab(2)) < 1e-3) return
        middle = geo(1) + (y + 0.5 - geo(2)) * ab(1) / ab(2)
        reach = (0.5 * width + 1.0) * sqrt(ab(1)**2 + ab(2)**2) / abs(ab(2)) + 1.0
        if (abs(middle) + reach > 1e8) return
        x0 = max(x0, floor(middle - reach))
        x1 = min(x1, ceiling(middle + reach))
    end subroutine line_row

    subroutine draw_disc(r, area, centre, radius, colour)
        type(gfx_cpu_t), intent(inout), target :: r
        integer, intent(in) :: area(4)
        real, intent(in) :: centre(2), radius
        integer(int32), intent(in) :: colour
        integer(int32), pointer, contiguous :: frame(:, :)
        real :: dy, reach
        integer :: y, x0, x1, m0, m1
        call c_f_pointer(r%place, frame, [r%width, r%height])
        do y = area(3), area(4)
            dy = y + 0.5 - centre(2)
            if (abs(dy) >= radius + 0.5) cycle
            reach = sqrt((radius + 0.5)**2 - dy**2) + 1.0
            x0 = max(area(1), floor(centre(1) - reach))
            x1 = min(area(2), ceiling(centre(1) + reach))
            m0 = x1 + 1
            m1 = x1
            if (radius - 0.5 > abs(dy)) then
                reach = sqrt((radius - 0.5)**2 - dy**2) - ROUNDING
                m0 = max(ceiling(centre(1) - reach - 0.5), x0)
                m1 = min(floor(centre(1) + reach - 0.5), x1)
                if (m0 > m1) then
                    m0 = x1 + 1
                    m1 = x1
                end if
            end if
            call paint_edge(x0, m0 - 1)
            call paint_run(r, colour, m0, m1, y)
            call paint_edge(m1 + 1, x1)
        end do
    contains
        subroutine paint_edge(from, to)
            integer, intent(in) :: from, to
            integer :: x, k
            do x = from, to
                k = in_255ths(0.5 + radius - sqrt((x + 0.5 - centre(1))**2 + dy**2))
                if (k > 0) frame(x + 1, y + 1) = over(mixed(colour, colour, k, k), frame(x + 1, y + 1))
            end do
        end subroutine paint_edge
    end subroutine draw_disc

    pure function premul(c, coverage) result(o)
        real, intent(in) :: c(4), coverage
        real :: o(4)
        o = [c(1:3) * c(4), c(4)] * coverage
    end function premul

    subroutine draw_picture(r, box, uv, col, texture, linear, area)
        !! An axis-aligned textured quad, as glyphs and images are. Texels at their own size are read in
        !! place, others sampled into a row first.
        type(gfx_cpu_t), intent(inout), target :: r
        real(c_float), intent(in) :: box(4), uv(4), col(4)
        integer, intent(in) :: texture, area(4)
        logical, intent(in) :: linear
        integer(int32), pointer, contiguous :: frame(:, :), tex(:, :)
        type(tint_t) :: tint
        integer :: w, h, shift(2)
        real :: base(2), step(2)
        logical :: at_own_size

        w = r%textures(texture)%width
        h = r%textures(texture)%height
        if (col(4) <= 0.0) return
        tint%straight = nint(max(0.0, min(1.0, col)) * 255.0)
        tint%premultiplied = colour_pixel(premul(max(0.0, min(1.0, col)), 1.0))
        tint%plain = all(tint%straight(1:3) == 255)

        call c_f_pointer(r%place, frame, [r%width, r%height])
        call texels_of(r%textures(texture), tex)
        if (.not. associated(tex)) return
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
    end subroutine draw_picture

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
        integer(int32) :: texel(area(2) - area(1) + 1, 2, 0:1) ! left and right one of each pixel in two rows
        integer :: held(0:1) ! these rows
        integer :: i, n, y, top, bottom, down, w, h
        n = size(line)
        held = 0
        w = size(tex, 1)
        h = size(tex, 2)
        do i = 1, n
            call neighbours(first(1) + (area(1) + i - 0.5 - corner(1)) * step(1), w, linear, left(i), right(i), part(i))
        end do
        do y = area(3), area(4)
            call neighbours(first(2) + (y + 0.5 - corner(2)) * step(2), h, linear, top, bottom, down)
            if (linear) then
                call fetch(top)
                call fetch(bottom)
                call mix_row(n, line, texel(:, :, slot(top)), texel(:, :, slot(bottom)), part, down)
            else
                do i = 1, n
                    line(i) = tex(left(i), top)
                end do
            end if
            call row_texels(n, frame(area(1) + 1:area(2) + 1, y + 1), line, tint)
        end do
    contains
        pure integer function slot(row)          ! neighbouring rows have different ones
            integer, intent(in) :: row
            slot = iand(row, 1)
        end function slot

        subroutine fetch(row)
            !! A row of texels serves several rows of pixels, so it is read once.
            integer, intent(in) :: row
            integer :: i, k
            k = slot(row)
            if (held(k) == row) return
            held(k) = row
            do i = 1, n
                texel(i, 1, k) = tex(left(i), row)
                texel(i, 2, k) = tex(right(i), row)
            end do
        end subroutine fetch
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

    pure subroutine mix_row(n, line, upper, lower, part, down)
        !! Four texels for each pixel, beside each other and in two rows.
        integer, intent(in) :: n, part(n), down
        integer(int32), intent(out) :: line(n)
        integer(int32), intent(in) :: upper(n, 2), lower(n, 2)
        integer(int64), parameter :: LOW = int(z'00FF00FF', int64), HALF = int(z'00800080', int64)
        integer(int64) :: t(4), w(4), a, b
        integer :: i
        do i = 1, n
            t = [upper(i, 1), upper(i, 2), lower(i, 1), lower(i, 2)]
            w(4) = ishft(part(i) * down + 128, -8)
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

    subroutine draw_triangle(r, list, tri, texture, linear, box)
        !! textured.frag over one triangle: colour times texel, premultiplied.
        type(gfx_cpu_t), intent(inout) :: r
        type(gfx_list_t), intent(in) :: list
        integer(c_int32_t), intent(in) :: tri(3)
        integer, intent(in) :: texture, box(4)
        logical, intent(in) :: linear
        real :: v(2, 3), uv(2, 3), col(4), area, w(3), px(2), tex(4), c(4)
        integer :: x, y, k
        do k = 1, 3
            v(:, k) = list%verts(1:2, tri(k) + 1)
            uv(:, k) = list%verts(3:4, tri(k) + 1)
        end do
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
        integer(c_int32_t), pointer, contiguous :: texels(:, :)
        c = [1.0, 1.0, 1.0, 1.0]
        if (.not. allocated(r%textures)) return
        if (id < 1 .or. id > size(r%textures)) return
        w = r%textures(id)%width
        h = r%textures(id)%height
        if (w == 0) return
        call texels_of(r%textures(id), texels)
        c = 0.0
        if (.not. associated(texels)) return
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
            t = real([ibits(texels(i + 1, j + 1), 0, 8), ibits(texels(i + 1, j + 1), 8, 8), &
                ibits(texels(i + 1, j + 1), 16, 8), ibits(texels(i + 1, j + 1), 24, 8)]) / 255.0
        end function texel
    end function sample

    subroutine blend(r, x, y, src)
        !! Premultiplied source over the destination.
        type(gfx_cpu_t), intent(inout) :: r
        integer, intent(in) :: x, y
        real, intent(in) :: src(4)
        integer(int32), pointer, contiguous :: frame(:, :)
        integer(int32) :: s
        s = colour_pixel(src)
        if (s == 0) return
        call c_f_pointer(r%place, frame, [r%width, r%height])
        frame(x + 1, y + 1) = over(s, frame(x + 1, y + 1))
    end subroutine blend

end module fortgfx_cpu
