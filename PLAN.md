# Plan of fortgfx

The best picture for the least work: on the processor first, since every computer has one, then on the GPU by the same rules.
[Rules for data in memory](https://github.com/lazy-fortran/.github/blob/main/DATA.md) apply.

## Destination

A window moved at 1920 x 1080 costs less than 3 ms of one core of a Ryzen 9 5950X with ffc, and a step of `example/speed.f90` never gets slower without a stated reason.
For equal pictures the painter reaches the speed of [Blend2D](https://blend2d.com) and [Vello CPU](https://github.com/linebender/vello), measured, not claimed.

## State, December 2026

One picture of 1920 x 1080, one core of a Ryzen 9 5950X, milliseconds:

| Work | ffc before | ffc | gfortran `-O2` | flang `-O3`, AVX2 |
|---|---:|---:|---:|---:|
| opaque area | 1.9 | 0.6 | 0.1 | 0.1 |
| translucent area | 227 | 6.8 | 1.8 | 0.6 |
| rounded rectangle over all | 1493 | 9.4 | 0.4 | 0.2 |
| opaque picture in its own size | 1.8 | 3.0 | 0.3 | 0.3 |
| translucent picture in its own size | 313 | 45 | 11 | 6.4 |
| picture scaled smoothly | 623 | 51 | 15 | 11 |
| 10,000 letters | | 55 | 4.5 | 10 |
| 1,000 translucent rounded rectangles | | 58 | 10 | 6.6 |
| the same below an opaque one | | 2.0 | 0.2 | 0.2 |
| one small change among them | | 1.6 | 0.1 | 0.1 |

"before" is the painter with real numbers, until December 2026. What is left between ffc and the others is the task of [fortback](https://github.com/lazy-fortran/fortback/blob/main/PLAN.md).

## Steps

- [x] **G1 Rows of integers.** All painting ends in five loops over a row: one colour, translucent colour, colour through coverage, pixels over pixels, copy. Four channels stand in one 64-bit integer, rounded
      exactly as division by 255. Rounded rectangles, lines and discs compute coverage only at their edges. Done when each case above is at least five times faster with ffc, none is slower with gfortran, and CPU
      and GPU agree as before.
- [x] **G2 Elements in tiles.** Boxes of all elements as arrays of their own, element numbers sorted into rows of tiles, memory of the last picture used again. A tile starts with the last opaque element that covers it
      wholly, and what lies below does not count as a change. Done when 1,000 hidden shapes cost less than a tenth of 1,000 visible ones.
- [ ] **G3 Scrolling.** Tiles whose content only moved are copied. As in [tinybrowser](https://github.com/tinybrowser-dev/tinybrowser/pull/937). Done when scrolling a page by one line repaints
      only the new line.
- [ ] **G4 Letters.** A run has font, colour, clip and start, a letter has number and position in 8 bytes. Shapes with 1 byte per pixel in a cache with four horizontal positions between pixels. Contrast corrected for dark
      and bright text. Terminals keep whole pixels.
- [ ] **G5 The list as a format.** Fixed widths, no addresses, pictures and letters by hash, parts with numbers, so that common memory and [network](https://github.com/lazy-fortran/fortos/blob/main/design/REMOTE.md)
      carry the same bytes. A checker with limits, tested with damaged lists. Before D5 of FortOS.
- [ ] **G6 Vector instructions.** The five loops with SSE2 on every x86-64 processor and AVX2 where `cpuid` reports it, produced by [fortback](https://github.com/lazy-fortran/fortback/blob/main/PLAN.md), not written by hand.
- [ ] **G7 Several cores.** Threads that wait between pictures, one row of tiles at a time. On FortOS after its threads.
- [ ] **G8 Comparison** with Blend2D and Vello CPU on the same lists: window, terminal, page, map with 50,000 points.
- [ ] **G9 GPU** in the same order of steps. On FortOS first the five loops as compute kernels on [fortgpu](https://github.com/lazy-fortran/fortgpu), since they
      exist and need no graphics engine. Done when the time for a moved window and the use of the processor are measured against G6, and the pictures agree as before.
      This measurement decides whether triangles through [fortshade](https://github.com/lazy-fortran/fortshade) follow.

## Precision

| Value | Bits | Largest error |
|---|---|---|
| colour and coverage | 8 | half a level for each rounding: one for an area, up to four for a tinted translucent texel |
| position between two texels | 8 | one level |
| letter position between pixels | 2 | an eighth of a pixel |

## Origin of methods

Each method names a publication that is at least 20 years old, or is our own. Code comes only from sources whose licence allows it, with its notice.

## Tests

`test_render` compares with exact pixels and with the GPU. `test_rows` compares each loop with one channel at a time for every pair of values. `example/speed.f90` measures the table above.
