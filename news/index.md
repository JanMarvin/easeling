# Changelog

## easeling 0.5.0

- Text drawn glyph by glyph, as marquee does, keeps its fonts and
  scripts. Family, weight and style are taken from the font file when
  the glyphs leave them open, glyphs outside the common Latin, Greek and
  Cyrillic blocks (CJK, Mongolian, math alphanumerics) are found in the
  font’s full character map, and glyphs without a character of their
  own, such as stretched brackets in equations or joined and vertical
  forms, are drawn as filled outlines. On R \>= 4.6 the weight axis of a
  variable font decides whether text is bold.
- Text runs also name their typeface for East Asian text, so spreadsheet
  software uses it for Chinese, Japanese and Korean characters too.
- Groups are drawn, so `grid.group()`, `grid.define()` with `grid.use()`
  and marquee text with code spans or highlights now show up.
  Compositing operators and group transformations are not supported and
  warn.
- Shapes clipped by a rounded rectangle keep their shape, and a rotated
  rectangle with a border clips to itself instead of its bounding box.
- Shapes with neither fill nor border are no longer written.
- [`easel_size()`](../reference/easel_size.md) takes sheet names, and
  converts stored column widths with the cell padding they already
  contain (ECMA-376); custom columns came out 5 px too wide.
- [`easel_read()`](../reference/easel_read.md) decodes character
  references, also in attributes, so a sheet named `R&D` is found;
  resolves shape guides in custom geometry; draws dash patterns with
  more than four dashes, miter limits below 1, padded or fully cropped
  pictures and groups without a transform; and sizes shapes without a
  transform from the same column widths as
  [`easel_size()`](../reference/easel_size.md). Shapes with unreadable
  coordinates are skipped with one warning, and invalid colors are
  treated as missing.
- Charts in [`easel_read()`](../reference/easel_read.md) need encharter
  (\>= 0.12).
- Text rotations are kept within one turn, and the device size is
  limited to what a drawing can hold (2348 inches).
- Font names longer than 200 bytes are refused, and an invalid `bg`
  color is reported before a file is written.
- The help pages render code and links.
- Improved hardening.

## easeling 0.4.0

- New [`easel_read()`](../reference/easel_read.md) reads a drawing back
  into R, and [`plot()`](https://rdrr.io/r/graphics/plot.default.html)
  redraws it: drawings written by
  [`easel_dev()`](../reference/easel_dev.md), drawings in `.xlsx`,
  `.xlsm`, `.xlsb` and `.xls` workbooks and in openxlsx2 `wbWorkbook`
  objects, including preset shapes, gradients, pictures, charts,
  slicers, diagrams, equations, and notes and threaded comments
  (`what = "comments"`). `all = TRUE` reads every drawing at once.
- Text and font names are written as UTF-8 whatever the encoding of the
  session, and text widths no longer depend on it.
- Words drawn as separate calls on one baseline now end up in a single
  shape, one run per word. gridtext, and through it ggtext, lays out
  marked-up titles that way, and every word used to become its own box
  sized by our estimate of its width.
- Super- and subscripts stay on the line as shifted runs instead of
  breaking it into separate shapes.
- Glyphs (R \>= 4.3) keep the positions the graphics engine gave them
  and are never merged.
- Nothing is drawn outside the canvas any more. Clip rectangles are
  intersected with the device, which `xpd = NA` can otherwise exceed,
  and raster cells are clipped one by one instead of only as a whole
  image.
- Rotated text now rotates the shape rather than the text inside it, so
  selecting a rotated axis label shows handles that follow the glyphs
  instead of an upright box. The text lands in the same place either
  way.
- An opaque raster cell no longer bleeds half a cell into a transparent
  neighbor. The overlap exists so that neighboring cells paint over each
  other’s antialiased seams, but nothing is drawn over a transparent
  cell, so the bleed ate into it.
- `width` and `height` take a `units` argument: `"in"`, `"cm"`, `"mm"`
  or `"px"` at 96 per inch.
- New `bg` argument for a background color. The default is still
  transparent, so the sheet shows through.
- New `symbolfamily` argument for the typeface asked for on plotmath
  symbols, for when the main font does not cover them.
- New [`font_match()`](../reference/font_match.md) reports which font
  was really measured. Writing a drawing on a machine that lacks the
  font it will be opened with is normal, and `systemfonts` substitutes
  without saying so.

## easeling 0.3.0

- [`easel_xml()`](../reference/easel_xml.md) renders plotting code
  straight to a DrawingML string with no file involved;
  `easel_dev(file=)` remains the file-based device.
- [`easel_size()`](../reference/easel_size.md) and
  `easel_dev(dims =, wb =)` size the device from real workbook cell
  geometry.
- Optional real font metrics through ‘systemfonts’ (`metrics =`), with a
  built-in table and user-supplied tables as alternatives.
- Text placement calibrated against Excel’s line layout (`text_voff`),
  with per-character vertical metrics for correct centering.
- Shaped clip paths (R \>= 4.1): exact for arbitrary simple regions
  (Greiner-Hormann polygon intersection); multi-ring and oversized
  regions fall back to their bounding box with a warning.
- Hard-edged alpha and luminance masks render as clips; soft and inverse
  masks warn and draw unmasked (not representable in DrawingML).
- Linear and radial gradient fills, including the radial focus position.
- Glyph API support (R \>= 4.3, e.g. ‘marquee’ typeset text) via an
  optional ‘systemfonts’ glyph-to-character mapping.
- Exact `custDash` patterns for all line types; evenodd paths keep their
  holes; runs on R \>= 3.6 with all newer graphics API behind version
  guards.
