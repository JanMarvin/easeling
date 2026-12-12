# Open a DrawingML graphics device for openxlsx2

Draws directly to a standalone DrawingML XML file containing `xdr:sp`
shapes, suitable for `openxlsx2::wb_add_drawing(xml = file)`. No
dependency on Cairo, FreeType, fontconfig, or xml2.

## Usage

``` r
easel_dev(
  file = tempfile(fileext = ".xml"),
  width = 6,
  height = 6,
  units = "in",
  pointsize = 12,
  fontname = "Calibri",
  bg = NA,
  symbolfamily = "",
  underline = FALSE,
  strikeout = FALSE,
  dims = NULL,
  wb = NULL,
  sheet = 1,
  text_voff = 0.35,
  metrics = NULL
)
```

## Arguments

- file:

  Path of the XML file to write. Defaults to a temp file. For a plain
  string instead of a file, see [`easel_xml()`](easel_xml.md).

- width, height:

  Device size, in `units`.

- units:

  Unit for `width` and `height`: `"in"` (default), `"cm"`, `"mm"` or
  `"px"`. Pixels are 96 per inch, the value spreadsheet applications
  use. Ignored when `dims` is given, since a cell region already fixes
  the size.

- pointsize:

  Default font pointsize.

- fontname:

  Default font typeface (matches
  [`openxlsx2::wb_add_font()`](https://janmarvin.github.io/openxlsx2/reference/wb_add_font.html)'s
  `name` argument), e.g. `"Calibri"`, `"Arial"`. Used whenever R itself
  doesn't request a specific family - i.e. whenever a plot's own
  `family`/`fontfamily` is unset or is one of R's generic aliases
  (`"sans"`, `"serif"`, `"mono"`, `"symbol"`, or `""`). If a plot sets
  an actual font name (e.g. `par(family = "Georgia")` or
  `theme_minimal(base_family = "Georgia")`), that takes priority over
  this default.

- bg:

  Background color drawn behind the plot. The default, `NA`, leaves the
  drawing transparent so the sheet shows through.

- symbolfamily:

  Typeface asked for on plotmath symbols. The glyphs are written as
  Unicode either way, so this only matters when `fontname` lacks them:
  `"Cambria Math"` is the usual choice on Windows. Empty (the default)
  keeps symbols in `fontname`.

- underline, strikeout:

  Apply underline/strikeout to all text on this device. Unlike
  `fontname`, these have no per-call R equivalent (base graphics has no
  underline/strikeout concept), so they're a device-wide setting.

- dims:

  Optionally, a cell range such as `"A1:G15"`. If given, `width` and
  `height` are ignored and computed from the region via
  [`easel_size()`](easel_size.md), so the plot fills that region exactly
  when later anchored to the same `dims`.

- wb, sheet:

  Passed to [`easel_size()`](easel_size.md) when `dims` is given: the
  `openxlsx2` workbook (and sheet, by name or index) to read actual
  column widths and row heights from.

- text_voff:

  Vertical text calibration in em: text boxes are center-anchored, and
  the baseline is placed `text_voff` em below the box center. The
  default `0.35` was calibrated against Excel's line layout for Calibri;
  LibreOffice's optimum is around 0.24, so text there sits ~0.1 em low.
  Increase to shift rendered text up, decrease to shift it down, if your
  spreadsheet application's line layout places it visibly off; see
  `system.file("examples", "calibrate_text.R", package = "easeling")`.

- metrics:

  Font metrics used for text layout (string widths, vertical centering,
  margins). `NULL` (default): use real metrics for `fontname` via the
  `systemfonts` package when it is installed, otherwise the built-in
  Calibri-like table. `FALSE`: always use the built-in table. Or a list
  with numeric components `widths`, `ascents`, `descents`, each of
  length 95 giving em fractions for the ASCII characters 32..126.
  Metrics only affect what R computes - rendering is always done by the
  spreadsheet application with the real font - but better metrics mean
  legend boxes, margins, and centering are sized for the text that will
  actually appear.

  The machine writing the file need not have the font it will be opened
  with, and `systemfonts` substitutes without saying so;
  [`font_match()`](font_match.md) reports which font was measured. To
  get real metrics for a font this machine lacks, install a replacement
  built to match it (Carlito for Calibri, Liberation Sans for Arial,
  Liberation Serif for Times New Roman), point `systemfonts` at the
  actual file with
  `systemfonts::register_font("Calibri", plain = "calibri.ttf")` before
  opening the device, or pass the numbers in `metrics` yourself.

## Value

The output file path, invisibly.

## Details

Text drawn glyph by glyph (R \>= 4.3, as marquee does) needs the
systemfonts package. Each glyph becomes its own text run in the font the
glyph came from; glyphs without a character of their own, such as
stretched brackets in equations or joined and vertical forms, are drawn
as filled outlines (systemfonts \>= 1.3.0, otherwise they are dropped
with a warning). Font variations other than weight have no DrawingML
equivalent. Groups are drawn where they are used; compositing operators
and group transformations are not supported.

## Examples

``` r
f <- easel_dev(width = 6, height = 4, fontname = "Georgia")
plot(1:10, (1:10)^2, type = "b")
dev.off()
#> agg_record_1d226ce0c475 
#>                       2 
```
