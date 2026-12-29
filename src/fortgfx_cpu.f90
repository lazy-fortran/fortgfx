module fortgfx_cpu
    !! The frame list drawn on the CPU into RGBA8, by the rules of the GPU
    !! shaders: fragments at pixel centres (top-left rule), the same distance
    !! functions, premultiplied blending into 8-bit unsigned normalised values
    !! (rounded after each blend), nearest or bilinear sampling clamped to the
    !! edge. It is the fallback without a GPU and the reference of the GPU tests.
    use iso_c_binding, only: c_float, c_int32_t
    use iso_fortran_env, only: int8
    use fortgfx_list
    implicit none
    private
    public :: gfx_cpu_t, cpu_render, cpu_texture_create, cpu_texture_update, &
        cpu_texture_release, cpu_layer_set, cpu_layer_release

    type :: cpu_texture_t
        integer :: width = 0, height = 0
        integer(int8), allocatable :: rgba(:, :, :)
    end type cpu_texture_t

    type :: cpu_layer_t
        integer :: count = 0
        real(c_float), allocatable :: shapes(:, :)
    end type cpu_layer_t

    type :: gfx_cpu_t
        integer :: width = 0, height = 0
        integer(int8), allocatable :: rgba(:, :, :) ! (4, width, height), the frame
        type(cpu_texture_t), allocatable :: textures(:)
        type(cpu_layer_t), allocatable :: layers(:)
    end type gfx_cpu_t

    ! Rows per band: each band is drawn by one thread, all batches in order.
    integer, parameter :: BAND_ROWS = 32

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
    end function cpu_texture_create

    subroutine cpu_texture_update(r, id, x, y, rgba)
        !! Straight RGBA at (x, y) (from 0) of a texture.
        type(gfx_cpu_t), intent(inout) :: r
        integer, intent(in) :: id, x, y
        integer(int8), intent(in) :: rgba(:, :, :)
        r%textures(id)%rgba(:, x + 1:x + size(rgba, 2), y + 1:y + size(rgba, 3)) = rgba
    end subroutine cpu_texture_update

    subroutine cpu_texture_release(r, id)
        type(gfx_cpu_t), intent(inout) :: r
        integer, intent(in) :: id
        if (id < 1 .or. id > size(r%textures)) return
        r%textures(id)%width = 0
        r%textures(id)%height = 0
        if (allocated(r%textures(id)%rgba)) deallocate (r%textures(id)%rgba)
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
        r%layers(id)%count = count
        r%layers(id)%shapes = shapes(:, 1:count)
    end subroutine cpu_layer_set

    subroutine cpu_layer_release(r, id)
        type(gfx_cpu_t), intent(inout) :: r
        integer, intent(in) :: id
        if (.not. allocated(r%layers)) return
        if (id < 1 .or. id > size(r%layers)) return
        r%layers(id)%count = 0
        if (allocated(r%layers(id)%shapes)) deallocate (r%layers(id)%shapes)
    end subroutine cpu_layer_release

    ! --- drawing ------------------------------------------------------------------

    subroutine cpu_render(r, list)
        type(gfx_cpu_t), intent(inout) :: r
        type(gfx_list_t), intent(in) :: list
        integer :: band
        if (r%width /= list%width .or. r%height /= list%height .or. &
            .not. allocated(r%rgba)) then
            if (allocated(r%rgba)) deallocate (r%rgba)
            r%width = list%width
            r%height = list%height
            allocate (r%rgba(4, r%width, r%height))
        end if
        ! Bands own disjoint rows, so they are drawn in parallel and each pixel
        ! still receives its fragments in list order.
        !$omp parallel do schedule(dynamic)
        do band = 0, (r%height - 1) / BAND_ROWS
            call render_band(r, list, band * BAND_ROWS, &
                min(r%height, (band + 1) * BAND_ROWS) - 1)
        end do
        !$omp end parallel do
    end subroutine cpu_render

    subroutine render_band(r, list, row0, row1)
        !! The whole list, drawn into rows row0..row1 only.
        type(gfx_cpu_t), intent(inout) :: r
        type(gfx_list_t), intent(in) :: list
        integer, intent(in) :: row0, row1
        integer :: b, k, clip(4), top, bottom
        call fill_area(r, unorm(list%clear), 0, r%width - 1, row0, row1)
        do b = 1, list%nbatches
            associate (bt => list%batches(b))
                if (bt%count <= 0 .or. bt%clip(3) <= 0 .or. bt%clip(4) <= 0) cycle
                top = max(bt%clip(2), row0)
                bottom = min(bt%clip(2) + bt%clip(4) - 1, row1)
                if (bottom < top) cycle
                clip = [bt%clip(1), top, bt%clip(3), bottom - top + 1]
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
    end subroutine render_band

    subroutine fill_area(r, q, x0, x1, y0, y1)
        !! One colour. Only the first row is written pixel by pixel, since a
        !! copy of a row costs far less.
        type(gfx_cpu_t), intent(inout) :: r
        integer(int8), intent(in) :: q(4)
        integer, intent(in) :: x0, x1, y0, y1
        integer :: x, y
        if (x0 > x1 .or. y0 > y1) return
        do x = x0 + 1, x1 + 1
            r%rgba(:, x, y0 + 1) = q
        end do
        do y = y0 + 2, y1 + 1
            call copy_row(4 * (x1 - x0 + 1), r%rgba(:, x0 + 1:x1 + 1, y0 + 1), &
                r%rgba(:, x0 + 1:x1 + 1, y))
        end do
    end subroutine fill_area

    pure subroutine copy_row(n, from, to)
        integer, intent(in) :: n
        integer(int8), intent(in) :: from(n)
        integer(int8), intent(out) :: to(n)
        to = from
    end subroutine copy_row

    subroutine draw_shape(r, s, clip, view)
        !! shape.vert's quad and shape.frag's coverage, per pixel.
        type(gfx_cpu_t), intent(inout) :: r
        real(c_float), intent(in) :: s(16), view(12)
        integer, intent(in) :: clip(4)
        real :: geo(4), fill(4), stroke(4), p(4), lo(2), hi(2), a(2), bb(2), c(2), d, rad
        real :: xf(4), extra(4)
        integer :: kind, x0, x1, y0, y1, x, y
        real :: px(2), out(4)
        geo = s(1:4)
        fill = s(5:8)
        stroke = s(9:12)
        p = s(13:16)
        xf = view(5:8)
        extra = view(9:12)
        kind = nint(p(3))
        select case (kind)
        case (GFX_RECT)
            lo = geo(1:2)
            hi = geo(1:2) + geo(3:4)
            if (p(1) > 0.0 .or. p(2) /= aint(p(2))) then
                lo = lo - 1.0
                hi = hi + 1.0
            end if
        case (GFX_LINE)
            a = xf(1) * geo(1:2) + xf(2:3)
            bb = xf(1) * geo(3:4) + xf(2:3)
            geo = [a, bb]
            rad = 0.5 * p(2) * merge(extra(2), 1.0, p(4) > 0.5) + 1.0
            p(2) = p(2) * merge(extra(2), 1.0, p(4) > 0.5)
            lo = min(a, bb) - rad
            hi = max(a, bb) + rad
        case default
            c = xf(1) * geo(1:2) + xf(2:3)
            d = max(geo(3) * merge(xf(4), extra(2), p(4) > 0.5), extra(1))
            geo = [c, 0.5 * d, 0.0]
            lo = c - 0.5 * d - 1.0
            hi = c + 0.5 * d + 1.0
        end select
        ! Pixels whose centres lie in [lo, hi), inside the clip and the target.
        y0 = max(int(ceiling(lo(2) - 0.5)), clip(2), 0)
        y1 = min(int(ceiling(hi(2) - 0.5)) - 1, clip(2) + clip(4) - 1, r%height - 1)
        if (y0 > y1) return
        x0 = max(int(ceiling(lo(1) - 0.5)), clip(1), 0)
        x1 = min(int(ceiling(hi(1) - 0.5)) - 1, clip(1) + clip(3) - 1, r%width - 1)
        if (x0 > x1) return
        ! A plain rectangle has uniform colour across its interior, so opaque ones
        ! write directly and translucent ones premultiply once outside the loop.
        if (kind == GFX_RECT .and. p(4) <= 0.5 .and. p(1) <= 0.0 .and. p(2) <= 0.0) then
            if (fill(4) <= 0.0) return
            if (fill(4) >= 1.0) then
                call fill_area(r, unorm(premul(fill, 1.0)), x0, x1, y0, y1)
                return
            end if
            out = premul(fill, 1.0)
            do y = y0, y1
                do x = x0, x1
                    call blend(r, x, y, out)
                end do
            end do
            return
        end if
        do y = y0, y1
            do x = x0, x1
                px = [x + 0.5, y + 0.5]
                out = shade(kind, px, geo, fill, stroke, p, x, y)
                call blend(r, x, y, out)
            end do
        end do
    end subroutine draw_shape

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
        !! Fast path for axis-aligned textured quads (glyphs and images),
        !! matching draw_triangle's top-left rule, sampling, and blending while
        !! rejecting out-of-band quads and transparent texels without work.
        type(gfx_cpu_t), intent(inout) :: r
        type(gfx_list_t), intent(in) :: list
        integer(c_int32_t), intent(in) :: qidx(6)
        integer, intent(in) :: texture, clip(4)
        logical, intent(in) :: linear
        real, parameter :: INV255 = 1.0 / 255.0
        integer :: i0, i1, i2, i3, ix0, ix1, iy0, iy1, x, y, tw, th, ti, tj, ta
        integer :: ti0, ti1, tj0, tj1, a00, a10, a01, a11
        real :: x0, y0, x1, y1, u0, v0, u1, v1, du, dv, col(4), a, inv_a, src(4), dst(4)
        real :: u_base, v_base, fx, fy, tx, ty, w00, w10, w01, w11, tcol(4)
        integer(int8) :: tb(4), b00(4), b10(4), b01(4), b11(4), solid_q(4)
        logical :: opaque_col
        integer :: shift(2)

        handled = .false.
        if (qidx(1) /= qidx(4) .or. qidx(3) /= qidx(5)) return
        i0 = qidx(1) + 1
        i1 = qidx(2) + 1
        i2 = qidx(3) + 1
        i3 = qidx(6) + 1
        x0 = list%verts(1, i0)
        y0 = list%verts(2, i0)
        x1 = list%verts(1, i2)
        y1 = list%verts(2, i2)
        if (x1 <= x0 .or. y1 <= y0) return
        if (list%verts(2, i1) /= y0 .or. list%verts(1, i1) /= x1 .or. &
            list%verts(1, i3) /= x0 .or. list%verts(2, i3) /= y1) return
        u0 = list%verts(3, i0)
        v0 = list%verts(4, i0)
        u1 = list%verts(3, i2)
        v1 = list%verts(4, i2)
        if (list%verts(4, i1) /= v0 .or. list%verts(3, i1) /= u1 .or. &
            list%verts(3, i3) /= u0 .or. list%verts(4, i3) /= v1) return
        if (.not. allocated(r%textures)) return
        if (texture < 1 .or. texture > size(r%textures)) return
        tw = r%textures(texture)%width
        th = r%textures(texture)%height
        if (tw <= 0 .or. th <= 0) return

        handled = .true.
        iy0 = max(int(ceiling(y0 - 0.5)), clip(2), 0)
        iy1 = min(int(ceiling(y1 - 0.5)) - 1, clip(2) + clip(4) - 1, r%height - 1)
        if (iy0 > iy1) return
        ix0 = max(int(ceiling(x0 - 0.5)), clip(1), 0)
        ix1 = min(int(ceiling(x1 - 0.5)) - 1, clip(1) + clip(3) - 1, r%width - 1)
        if (ix0 > ix1) return

        col = list%verts(5:8, i0)
        if (col(4) <= 0.0) return
        opaque_col = col(4) >= 1.0
        if (opaque_col) solid_q = unorm([col(1:3), 1.0])
        u_base = u0 * real(tw)
        v_base = v0 * real(th)
        du = (u1 - u0) * real(tw) / (x1 - x0)
        dv = (v1 - v0) * real(th) / (y1 - y0)

        ! A picture at its own size, one texel for each pixel, needs no sampling.
        shift = nint([u_base - x0, v_base - y0])
        if (all(col >= 1.0) .and. all([du, dv] == 1.0) .and. all([u_base - x0, v_base - y0] == real(shift)) .and. &
            ix0 + shift(1) >= 0 .and. ix1 + shift(1) < tw .and. iy0 + shift(2) >= 0 .and. iy1 + shift(2) < th) then
            call copy_picture(r, texture, shift, ix0, ix1, iy0, iy1)
            return
        end if

        associate (tex => r%textures(texture)%rgba)
            if (.not. linear) then
                do y = iy0, iy1
                    tj = min(th - 1, max(0, int(floor(v_base + (real(y) + 0.5 - y0) * dv)))) + 1
                    do x = ix0, ix1
                        ti = min(tw - 1, max(0, int(floor(u_base + (real(x) + 0.5 - x0) * du)))) + 1
                        tb = tex(:, ti, tj)
                        ta = iand(int(tb(4)), 255)
                        if (ta == 0) cycle
                        if (tb(1) == -1_int8 .and. tb(2) == -1_int8 .and. tb(3) == -1_int8) then
                            if (ta == 255 .and. opaque_col) then
                                r%rgba(:, x + 1, y + 1) = solid_q
                                cycle
                            end if
                            a = col(4) * (real(ta) * INV255)
                            src(1:3) = col(1:3) * a
                            src(4) = a
                        else
                            a = col(4) * (real(ta) * INV255)
                            src(1:3) = col(1:3) * (real(iand(int(tb(1:3)), 255)) * INV255) * a
                            src(4) = a
                        end if
                        if (a >= 1.0) then
                            r%rgba(:, x + 1, y + 1) = unorm(src)
                        else
                            inv_a = 1.0 - a
                            dst = real(iand(int(r%rgba(:, x + 1, y + 1)), 255)) * INV255
                            r%rgba(:, x + 1, y + 1) = unorm(src + dst * inv_a)
                        end if
                    end do
                end do
            else
                do y = iy0, iy1
                    fy = v_base + (real(y) + 0.5 - y0) * dv - 0.5
                    tj0 = int(floor(fy))
                    ty = fy - real(tj0)
                    tj1 = min(th - 1, max(0, tj0 + 1)) + 1
                    tj0 = min(th - 1, max(0, tj0)) + 1
                    do x = ix0, ix1
                        fx = u_base + (real(x) + 0.5 - x0) * du - 0.5
                        ti0 = int(floor(fx))
                        tx = fx - real(ti0)
                        ti1 = min(tw - 1, max(0, ti0 + 1)) + 1
                        ti0 = min(tw - 1, max(0, ti0)) + 1
                        b00 = tex(:, ti0, tj0)
                        b10 = tex(:, ti1, tj0)
                        b01 = tex(:, ti0, tj1)
                        b11 = tex(:, ti1, tj1)
                        a00 = iand(int(b00(4)), 255)
                        a10 = iand(int(b10(4)), 255)
                        a01 = iand(int(b01(4)), 255)
                        a11 = iand(int(b11(4)), 255)
                        if (a00 + a10 + a01 + a11 == 0) cycle
                        w00 = (1.0 - tx) * (1.0 - ty)
                        w10 = tx * (1.0 - ty)
                        w01 = (1.0 - tx) * ty
                        w11 = tx * ty
                        a = col(4) * (w00 * a00 + w10 * a10 + w01 * a01 + w11 * a11) * INV255
                        if (b00(1) == -1_int8 .and. b10(1) == -1_int8 .and. &
                            b01(1) == -1_int8 .and. b11(1) == -1_int8 .and. &
                            b00(2) == -1_int8 .and. b10(2) == -1_int8 .and. &
                            b01(2) == -1_int8 .and. b11(2) == -1_int8 .and. &
                            b00(3) == -1_int8 .and. b10(3) == -1_int8 .and. &
                            b01(3) == -1_int8 .and. b11(3) == -1_int8) then
                            src(1:3) = col(1:3) * a
                            src(4) = a
                        else
                            tcol(1:3) = (w00 * real(iand(int(b00(1:3)), 255)) + &
                                w10 * real(iand(int(b10(1:3)), 255)) + &
                                w01 * real(iand(int(b01(1:3)), 255)) + &
                                w11 * real(iand(int(b11(1:3)), 255))) * INV255
                            src(1:3) = col(1:3) * tcol(1:3) * a
                            src(4) = a
                        end if
                        if (a >= 1.0) then
                            r%rgba(:, x + 1, y + 1) = unorm(src)
                        else
                            inv_a = 1.0 - a
                            dst = real(iand(int(r%rgba(:, x + 1, y + 1)), 255)) * INV255
                            r%rgba(:, x + 1, y + 1) = unorm(src + dst * inv_a)
                        end if
                    end do
                end do
            end if
        end associate
    end function try_draw_quad

    subroutine copy_picture(r, texture, shift, ix0, ix1, iy0, iy1)
        !! Texel (x, y) + shift for each pixel, blended where it is translucent.
        type(gfx_cpu_t), intent(inout) :: r
        integer, intent(in) :: texture, shift(2), ix0, ix1, iy0, iy1
        integer :: x, y, tx, ty
        real :: src(4)
        associate (tex => r%textures(texture)%rgba)
            do y = iy0, iy1
                ty = y + shift(2) + 1
                if (all(tex(4, ix0 + shift(1) + 1:ix1 + shift(1) + 1, ty) == -1_int8)) then
                    r%rgba(:, ix0 + 1:ix1 + 1, y + 1) = tex(:, ix0 + shift(1) + 1:ix1 + shift(1) + 1, ty)
                    cycle
                end if
                do x = ix0, ix1
                    tx = x + shift(1) + 1
                    if (tex(4, tx, ty) == 0_int8) cycle
                    src = real(iand(int(tex(:, tx, ty)), 255)) / 255.0
                    src(1:3) = src(1:3) * src(4)
                    call blend(r, x, y, src)
                end do
            end do
        end associate
    end subroutine copy_picture

    subroutine draw_triangle(r, list, tri, texture, linear, clip)
        !! textured.frag over one triangle: colour times texel, premultiplied.
        type(gfx_cpu_t), intent(inout) :: r
        type(gfx_list_t), intent(in) :: list
        integer(c_int32_t), intent(in) :: tri(3)
        integer, intent(in) :: texture, clip(4)
        logical, intent(in) :: linear
        real :: v(2, 3), uv(2, 3), col(4), area, w(3), px(2), tex(4), c(4)
        integer :: x0, x1, y0, y1, x, y, k
        do k = 1, 3
            v(:, k) = list%verts(1:2, tri(k) + 1)
            uv(:, k) = list%verts(3:4, tri(k) + 1)
        end do
        y0 = max(int(ceiling(minval(v(2, :)) - 0.5)), clip(2), 0)
        y1 = min(int(ceiling(maxval(v(2, :)) - 0.5)) - 1, clip(2) + clip(4) - 1, r%height - 1)
        if (y0 > y1) return
        x0 = max(int(ceiling(minval(v(1, :)) - 0.5)), clip(1), 0)
        x1 = min(int(ceiling(maxval(v(1, :)) - 0.5)) - 1, clip(1) + clip(3) - 1, r%width - 1)
        if (x0 > x1) return
        col = list%verts(5:8, tri(1) + 1)
        area = edge(v(:, 1), v(:, 2), v(:, 3))
        if (area == 0.0) return
        do y = y0, y1
            do x = x0, x1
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
        !! Premultiplied source over the destination: one, one minus source alpha.
        type(gfx_cpu_t), intent(inout) :: r
        integer, intent(in) :: x, y
        real, intent(in) :: src(4)
        real :: dst(4)
        dst = real(iand(int(r%rgba(:, x + 1, y + 1)), 255)) / 255.0
        r%rgba(:, x + 1, y + 1) = unorm(src + dst * (1.0 - src(4)))
    end subroutine blend

    elemental integer(int8) function unorm(v)
        !! A value 0..1 as an 8-bit unsigned normalised number (round to nearest).
        real, intent(in) :: v
        integer :: i
        i = nint(max(0.0, min(1.0, v)) * 255.0)
        unorm = int(i - 256 * (i / 128), int8)
    end function unorm

end module fortgfx_cpu
