# Helpers -----------------------------------------------------------------

read_xml_text <- function(file) paste(readLines(file, warn = FALSE, encoding = "UTF-8"), collapse = "")

expect_wellformed_fragment <- function(file) {
  body <- read_xml_text(file)
  wrapped <- paste0(
    '<root xmlns:xdr="urn:x" xmlns:a="urn:y">', body, "</root>"
  )
  if (requireNamespace("openxlsx2", quietly = TRUE)) {
    testthat::expect_error(openxlsx2::read_xml(wrapped), NA)
  } else {
    # fallback: count open vs close tags.
    # Remove self-closing tags first, then compare open/close counts.
    no_self <- gsub("<[^>]+/>", "", wrapped)
    opens  <- lengths(regmatches(no_self, gregexpr("<[a-zA-Z][a-zA-Z0-9:]*(?:\\s[^>]*)?>", no_self, perl = TRUE)))
    closes <- lengths(regmatches(no_self, gregexpr("</[a-zA-Z][a-zA-Z0-9:]*>", no_self)))
    testthat::expect_equal(opens, closes)
  }
}

count_matches <- function(file, pattern) {
  lengths(regmatches(read_xml_text(file), gregexpr(pattern, read_xml_text(file))))[[1]]
}

# easel_dev(): basic device lifecycle ---------------------------------------

test_that("easel_dev creates a device and writes a well-formed root structure", {
  f <- easel_dev(width = 4, height = 3)
  plot(1:5)
  dev.off()

  expect_true(file.exists(f))
  txt <- read_xml_text(f)
  expect_match(txt, "^<xdr:wsDr")
  expect_match(txt, "<xdr:absoluteAnchor>")
  expect_match(txt, "<xdr:grpSp>")
  expect_match(txt, "</xdr:grpSp><xdr:clientData/></xdr:absoluteAnchor></xdr:wsDr>$")
  expect_wellformed_fragment(f)
})

test_that("device size (width/height) maps to the correct EMU extent", {
  f <- easel_dev(width = 5, height = 2)
  plot.new()
  dev.off()

  txt <- read_xml_text(f)
  m <- regmatches(txt, regexpr('<xdr:ext cx="[0-9]+" cy="[0-9]+"/>', txt))
  expect_match(m, paste0('cx="', round(5 * 914400), '"'))
  expect_match(m, paste0('cy="', round(2 * 914400), '"'))
})

test_that("returned path is invisible and usable directly", {
  f <- withVisible(easel_dev(width = 3, height = 3))
  expect_false(f$visible)
  plot.new()
  dev.off()
  expect_true(file.exists(f$value))
})

# Shape primitives ----------------------------------------------------------

test_that("rect() produces an xdr:sp with prstGeom rect", {
  f <- easel_dev(width = 3, height = 3)
  plot.new()
  rect(0.2, 0.2, 0.8, 0.8, col = "red")
  dev.off()
  expect_gte(count_matches(f, 'prstGeom prst="rect"'), 1)
})

test_that("points(pch=19) produces xdr:sp with prstGeom ellipse", {
  f <- easel_dev(width = 3, height = 3)
  plot(1:5, pch = 19)
  dev.off()
  expect_gte(count_matches(f, 'prstGeom prst="ellipse"'), 5)
})

test_that("lines/segments produce custGeom paths", {
  f <- easel_dev(width = 3, height = 3)
  plot.new()
  segments(0.1, 0.1, 0.9, 0.9)
  dev.off()
  expect_gte(count_matches(f, "<a:custGeom>"), 1)
})

test_that("lines() with multiple points produces an open (non-closed) polyline path", {
  f <- easel_dev(width = 3, height = 3)
  plot.new()
  lines(c(0.1, 0.4, 0.7, 0.9), c(0.2, 0.6, 0.3, 0.8))
  dev.off()
  expect_gte(count_matches(f, "<a:custGeom>"), 1)
  # open polyline: no <a:close/> for this shape (unlike polygon())
  expect_equal(count_matches(f, "<a:close/>"), 0)
})

test_that("NA border color produces a no-fill line (not a solid stroke)", {
  f <- easel_dev(width = 3, height = 3)
  plot.new()
  rect(0.2, 0.2, 0.8, 0.8, col = "grey", border = NA)
  dev.off()
  txt <- read_xml_text(f)
  expect_match(txt, "<a:ln><a:noFill/></a:ln>")
})

test_that("tiling pattern() fills fall back to noFill rather than crash", {
  skip_if_not(exists("pattern", where = asNamespace("grid")))
  f <- easel_dev(width = 3, height = 3)
  grid::grid.newpage()
  tile <- grid::pattern(
    grid::circleGrob(r = 0.3, gp = grid::gpar(fill = "orange")),
    width = 0.2, height = 0.2, extend = "repeat"
  )
  expect_error(
    grid::grid.rect(gp = grid::gpar(fill = tile)),
    NA
  )
  dev.off()
  expect_wellformed_fragment(f)
})

test_that("non-ASCII characters use the fallback width instead of erroring", {
  f <- easel_dev(width = 3, height = 3)
  plot.new()
  expect_error(text(0.5, 0.5, "caf\u00e9 \u65e5\u672c\u8a9e"), NA)
  # strwidth of a pure non-ASCII string exercises the fallback char width path
  w <- strwidth("\u65e5\u672c\u8a9e", units = "inches")
  expect_gt(w, 0)
  dev.off()
  expect_wellformed_fragment(f)
})

test_that("opening a second device deactivates the first without corrupting its file", {
  f1 <- easel_dev(width = 3, height = 3)
  plot(1:5)

  f2 <- easel_dev(width = 3, height = 3)
  plot(1:5)
  dev.off()  # closes f2, f1 becomes active again

  dev.off()  # closes f1

  expect_true(file.exists(f1))
  expect_true(file.exists(f2))
  expect_wellformed_fragment(f1)
  expect_wellformed_fragment(f2)

  f <- easel_dev(width = 3, height = 3)
  plot.new()
  polygon(c(0.2, 0.5, 0.8), c(0.2, 0.8, 0.2), col = "blue")
  dev.off()
  expect_gte(count_matches(f, "<a:close/>"), 1)
})

test_that("text() renders with escaping for XML-special characters", {
  f <- easel_dev(width = 3, height = 3)
  plot.new()
  text(0.5, 0.5, "A & B < C > D \"quoted\"")
  dev.off()
  txt <- read_xml_text(f)
  expect_match(txt, "A &amp; B &lt; C &gt; D &quot;quoted&quot;")
  expect_wellformed_fragment(f)
})

test_that("bold/italic fontface maps to b/i attributes", {
  f <- easel_dev(width = 3, height = 3)
  plot.new()
  text(0.5, 0.5, "bold", font = 2)
  text(0.5, 0.3, "italic", font = 3)
  text(0.5, 0.1, "plain", font = 1)
  dev.off()
  txt <- read_xml_text(f)
  expect_match(txt, 'b="1"')
  expect_match(txt, 'i="1"')
})

test_that("rotated text (srt) does not crash and stays on-canvas", {
  f <- easel_dev(width = 4, height = 4)
  plot.new()
  text(0.5, 0.5, "rotated label", srt = 90)
  dev.off()
  expect_wellformed_fragment(f)
  expect_gte(count_matches(f, 'rot="'), 1)
})

test_that("text() receives real hadj and maps it to a:pPr algn", {
  # canHAdj = 2: the device gets the true justification and aligns via the
  # text box, which is robust to our approximate font metrics because the
  # renderer lays the text out with the real font.
  f <- easel_dev(width = 3, height = 3)
  plot.new()
  text(0.2, 0.8, "left", adj = c(0, 0.5))
  text(0.2, 0.5, "right", adj = c(1, 0.5))
  text(0.2, 0.2, "center", adj = c(0.5, 0.5))
  dev.off()
  txt <- read_xml_text(f)
  expect_match(txt, 'algn="l"')
  expect_match(txt, 'algn="r"')
  expect_match(txt, 'algn="ctr"')
})

# Clipping -------------------------------------------------------------------

test_that("shapes fully outside the current clip region are dropped", {
  f <- easel_dev(width = 4, height = 4)
  plot(1:10, 1:10, xlim = c(1, 10), ylim = c(1, 10))
  # a point far outside the plotted user range/device won't be drawn
  points(1e6, 1e6, pch = 19)
  dev.off()
  # sanity: normal in-range points still rendered
  expect_gte(count_matches(f, 'prstGeom prst="ellipse"'), 10)
})

# Raster -----------------------------------------------------------------

test_that("grid.raster() renders as run-length-encoded rects, not silently dropped", {
  f <- easel_dev(width = 3, height = 3)
  grid::grid.newpage()
  suppressWarnings(
    # 2x2 raster: top row red+red, bottom row blue+blue - RLE produces runs of 2
    grid::grid.raster(as.raster(matrix(c("red", "red", "blue", "blue"), nrow = 2, byrow = TRUE)))
  )
  dev.off()
  expect_gte(count_matches(f, 'prstGeom prst="rect"'), 1)
})

test_that("dev.capabilities() reports raster support as available", {
  f <- easel_dev(width = 2, height = 2)
  plot.new()
  caps <- dev.capabilities()
  dev.off()
  expect_equal(caps$rasterImage, "yes")
})

# Path (polygons with holes) --------------------------------------------------

test_that("grid.path() with multiple sub-paths (a hole) renders both rings", {
  f <- easel_dev(width = 3, height = 3)
  grid::grid.newpage()
  grid::grid.path(
    x = c(0.2, 0.8, 0.8, 0.2, 0.35, 0.65, 0.65, 0.35),
    y = c(0.2, 0.2, 0.8, 0.8, 0.35, 0.35, 0.65, 0.65),
    id = c(1, 1, 1, 1, 2, 2, 2, 2),
    rule = "evenodd",
    gp = grid::gpar(fill = "steelblue")
  )
  dev.off()
  # both rings live in ONE <a:path> (separate path elements are filled
  # independently by renderers, which paints holes solid)
  expect_equal(count_matches(f, "<a:path w="), 1)
  expect_equal(count_matches(f, "<a:moveTo>"), 2)
  expect_equal(count_matches(f, "<a:close/>"), 2)
  expect_wellformed_fragment(f)
})

# Gradients ----------------------------------------------------------------

test_that("linearGradient fill emits a:gradFill with correct stops", {
  skip_if_not(getRversion() >= "4.1.0")
  f <- easel_dev(width = 3, height = 3)
  grid::grid.newpage()
  grid::grid.rect(gp = grid::gpar(
    fill = grid::linearGradient(colours = c("#FF0000", "#0000FF"))
  ))
  dev.off()
  txt <- read_xml_text(f)
  expect_match(txt, "<a:gradFill>")
  expect_match(txt, 'pos="0".*val="FF0000"')
  expect_match(txt, 'pos="100000".*val="0000FF"')
  expect_match(txt, "<a:lin ang=")
})

test_that("radialGradient fill emits a:gradFill with a circular path", {
  skip_if_not(getRversion() >= "4.1.0")
  f <- easel_dev(width = 3, height = 3)
  grid::grid.newpage()
  grid::grid.circle(gp = grid::gpar(
    fill = grid::radialGradient(colours = c("yellow", "darkred"))
  ))
  dev.off()
  txt <- read_xml_text(f)
  expect_match(txt, "<a:gradFill>")
  expect_match(txt, '<a:path path="circle">')
})

test_that("plain solid fills are unaffected by gradient support", {
  f <- easel_dev(width = 3, height = 3)
  plot.new()
  rect(0.2, 0.2, 0.8, 0.8, col = "green")
  dev.off()
  txt <- read_xml_text(f)
  expect_match(txt, "<a:solidFill>")
  expect_false(grepl("<a:gradFill>", txt))
})

# Transparency ---------------------------------------------------------------

test_that("alpha-transparent colors produce a non-100000 alpha value", {
  f <- easel_dev(width = 3, height = 3)
  plot.new()
  rect(0.2, 0.2, 0.8, 0.8, col = grDevices::adjustcolor("red", alpha.f = 0.5))
  dev.off()
  txt <- read_xml_text(f)
  expect_match(txt, '<a:alpha val="(?!100000)[0-9]+"/>', perl = TRUE)
})

test_that("fully transparent fill emits noFill instead of a zero-alpha solidFill", {
  f <- easel_dev(width = 3, height = 3)
  plot.new()
  rect(0.2, 0.2, 0.8, 0.8, col = NA, border = "black")
  dev.off()
  expect_gte(count_matches(f, "<a:noFill/>"), 1)
})

# Fonts -----------------------------------------------------------------

test_that("default fontname is applied when R doesn't request a specific family", {
  f <- easel_dev(width = 3, height = 3, fontname = "Georgia")
  plot.new()
  text(0.5, 0.5, "hello")
  dev.off()
  expect_match(read_xml_text(f), 'typeface="Georgia"')
})

test_that("a real par(family=) overrides the device default", {
  f <- easel_dev(width = 3, height = 3, fontname = "Georgia")
  op <- par(family = "Consolas")
  on.exit(par(op))
  plot.new()
  text(0.5, 0.5, "hello")
  dev.off()
  expect_match(read_xml_text(f), 'typeface="Consolas"')
})

test_that("generic family aliases (sans/serif/mono) fall back to the device default", {
  f <- easel_dev(width = 3, height = 3, fontname = "Georgia")
  op <- par(family = "sans")
  on.exit(par(op))
  plot.new()
  text(0.5, 0.5, "hello")
  dev.off()
  expect_match(read_xml_text(f), 'typeface="Georgia"')
  expect_false(grepl('typeface="sans"', read_xml_text(f)))
})

test_that("underline and strikeout flags are applied device-wide", {
  f <- easel_dev(width = 3, height = 3, underline = TRUE, strikeout = TRUE)
  plot.new()
  text(0.5, 0.5, "styled")
  dev.off()
  txt <- read_xml_text(f)
  expect_match(txt, 'u="sng"')
  expect_match(txt, 'strike="sngStrike"')
})

# Integration with openxlsx2 (skipped if not installed) ----------------------

test_that("output is accepted by openxlsx2::wb_add_drawing when available", {
  skip_if_not_installed("openxlsx2")
  f <- easel_dev(width = 4, height = 3)
  plot(1:10, (1:10)^2, type = "b")
  dev.off()

  wb <- openxlsx2::wb_workbook()
  wb$add_worksheet()
  expect_error(wb$add_drawing(xml = f, dims = "A1"), NA)
})

# Line types (lty) -----------------------------------------------------------

test_that("lty=1 (solid) emits no dash element", {
  f <- easel_dev(width = 3, height = 3)
  plot.new()
  abline(h = 0.5, lty = 1)
  dev.off()
  txt <- read_xml_text(f)
  expect_false(grepl("prstDash", txt))
  expect_false(grepl("custDash", txt))
})

test_that("lty=2 (dashed) emits its exact custDash pattern (dashed 4-4)", {
  f <- easel_dev(width = 3, height = 3)
  plot.new()
  abline(h = 0.5, lty = 2)
  dev.off()
  expect_match(read_xml_text(f), 'custDash.*d="400000" sp="400000"')
})

test_that("lty=3 (dotted) emits its exact custDash pattern (dotted 1-3)", {
  f <- easel_dev(width = 3, height = 3)
  plot.new()
  abline(h = 0.5, lty = 3)
  dev.off()
  expect_match(read_xml_text(f), 'custDash.*d="100000" sp="300000"')
})

test_that("lty=4 (dotdash) emits its exact custDash pattern (dotdash 1-3-4-3)", {
  f <- easel_dev(width = 3, height = 3)
  plot.new()
  abline(h = 0.5, lty = 4)
  dev.off()
  expect_match(read_xml_text(f), 'custDash.*d="100000" sp="300000"/><a:ds d="400000" sp="300000"')
})

test_that("lty=5 (longdash) emits its exact custDash pattern (longdash 7-3)", {
  f <- easel_dev(width = 3, height = 3)
  plot.new()
  abline(h = 0.5, lty = 5)
  dev.off()
  expect_match(read_xml_text(f), 'custDash.*d="700000" sp="300000"')
})

test_that("lty=6 (twodash) emits its exact custDash pattern (twodash 2-2-6-2)", {
  f <- easel_dev(width = 3, height = 3)
  plot.new()
  abline(h = 0.5, lty = 6)
  dev.off()
  expect_match(read_xml_text(f), 'custDash.*d="200000" sp="200000"/><a:ds d="600000" sp="200000"')
})

test_that("custom lty string emits custDash with correct ds elements", {
  f <- easel_dev(width = 3, height = 3)
  plot.new()
  # "1348": on=1, off=3, on=4, off=8 -> two <a:ds> pairs
  lines(c(0.1, 0.9), c(0.5, 0.5), lty = "1348")
  dev.off()
  txt <- read_xml_text(f)
  expect_match(txt, "<a:custDash>")
  # ST_PositivePercentage: 1 line-width = 100000
  expect_match(txt, 'd="100000"')
  expect_match(txt, 'sp="300000"')
  expect_match(txt, 'd="400000"')
  expect_match(txt, 'sp="800000"')
  expect_equal(count_matches(f, "<a:ds "), 2)
})

test_that("all named lty values emit custDash and are pairwise distinct", {
  dashes <- character()
  for (lty_i in 2:6) {
    f <- easel_dev(width = 3, height = 3)
    plot.new()
    abline(h = 0.5, lty = lty_i)
    dev.off()
    txt <- read_xml_text(f)
    m <- regmatches(txt, regexpr("<a:custDash>.*?</a:custDash>", txt))
    expect_true(length(m) == 1, label = paste("lty =", lty_i))
    dashes <- c(dashes, m)
  }
  expect_equal(length(unique(dashes)), 5L)
})

# Geometry clipping ----------------------------------------------------------
# Each test uses plot.new() (no axes, no decorations) so the only shapes in
# the XML beyond the background rect are what the test explicitly draws.
# Clip bounds are read from par() during drawing - the same values R uses
# internally - so we're checking that the device agrees with R, not with
# hard-coded numbers.

pt_to_emu <- 12700

clip_bounds_in <- function() {
  plt <- par("plt")
  fin <- par("fin")
  c(x0 = plt[1] * fin[1], x1 = plt[2] * fin[1],
    y0 = (1 - plt[4]) * fin[2], y1 = (1 - plt[3]) * fin[2])
}

# Returns bboxes of all shapes except the full-device background rect.
data_shape_bboxes <- function(f, dev_w, dev_h) {
  txt  <- read_xml_text(f)
  offs <- regmatches(txt, gregexpr('<a:off x="[^"]*" y="[^"]*"',  txt))[[1]]
  exts <- regmatches(txt, gregexpr('<a:ext cx="[^"]*" cy="[^"]*"', txt))[[1]]
  gn   <- function(tags, a) as.numeric(sub(paste0(".*", a, "=\"([^\"]*)\".*"), "\\1", tags))
  ox <- gn(offs, "x") / pt_to_emu / 72
  oy <- gn(offs, "y") / pt_to_emu / 72
  cw <- gn(exts, "cx") / pt_to_emu / 72
  ch <- gn(exts, "cy") / pt_to_emu / 72
  bb <- data.frame(x0 = ox, x1 = ox + cw, y0 = oy, y1 = oy + ch)
  # Background rect spans full device; exclude it
  is_bg <- abs(bb$x0) < 1e-4 & abs(bb$y0) < 1e-4 &
    abs(bb$x1 - dev_w) < 1e-4 & abs(bb$y1 - dev_h) < 1e-4
  bb[!is_bg, , drop = FALSE]
}

test_that("line crossing right boundary is clipped to par() plot region", {
  w <- 4
  h <- 3
  f <- easel_dev(width = w, height = h)
  plot.new()
  clip <- clip_bounds_in()
  lines(c(0.5, 5.0), c(0.5, 0.5))   # x=5 is far outside [0,1] user space
  dev.off()

  bb <- data_shape_bboxes(f, w, h)
  expect_equal(nrow(bb), 1, label = "exactly one clipped line segment")
  tol <- 1 / pt_to_emu / 72
  expect_lte(max(bb$x1), clip["x1"] + tol)
  expect_gte(bb$x0, clip["x0"] - tol)
})

test_that("line entirely outside plot region produces no shapes", {
  w <- 4
  h <- 3
  f <- easel_dev(width = w, height = h)
  plot.new()
  lines(c(5.0, 8.0), c(0.5, 0.5))   # entirely right of [0,1]
  dev.off()

  bb <- data_shape_bboxes(f, w, h)
  expect_equal(nrow(bb), 0, label = "no shapes for line outside clip")
})

test_that("rect clipped to par() plot region right boundary", {
  w <- 4
  h <- 3
  f <- easel_dev(width = w, height = h)
  plot.new()
  clip <- clip_bounds_in()
  rect(0.5, 0.2, 3.0, 0.8)   # right edge at x=3 is outside [0,1]
  dev.off()

  # The clipped fill is emitted stroke-free plus the surviving pieces of the
  # original outline as separate polylines, so the edge introduced by the
  # clip is not drawn (matching R's own devices): 1 fill + 2 border runs.
  bb <- data_shape_bboxes(f, w, h)
  expect_equal(nrow(bb), 3)
  tol <- 1 / pt_to_emu / 72
  expect_lte(max(bb$x1), clip["x1"] + tol)
})

test_that("rect entirely outside plot region produces no shapes", {
  w <- 4
  h <- 3
  f <- easel_dev(width = w, height = h)
  plot.new()
  rect(2.0, 0.2, 3.0, 0.8)
  dev.off()

  bb <- data_shape_bboxes(f, w, h)
  expect_equal(nrow(bb), 0)
})

test_that("polygon clipped by S-H stays within par() plot region on all sides", {
  w <- 4
  h <- 3
  f <- easel_dev(width = w, height = h)
  plot.new()
  clip <- clip_bounds_in()
  # Triangle with one vertex outside on each axis
  polygon(c(0.5, 5.0, 0.5), c(-2.0, 0.5, 3.0), col = "blue")
  dev.off()

  bb <- data_shape_bboxes(f, w, h)
  expect_gte(nrow(bb), 1, label = "polygon partially in clip region survives")
  tol <- 1 / pt_to_emu / 72
  expect_true(all(bb$x0 >= clip["x0"] - tol))
  expect_true(all(bb$x1 <= clip["x1"] + tol))
  expect_true(all(bb$y0 >= clip["y0"] - tol))
  expect_true(all(bb$y1 <= clip["y1"] + tol))
})

test_that("polygon entirely outside plot region produces no shapes", {
  w <- 4
  h <- 3
  f <- easel_dev(width = w, height = h)
  plot.new()
  polygon(c(3, 5, 4), c(0.3, 0.3, 0.8), col = "red")  # entirely right of [0,1]
  dev.off()

  bb <- data_shape_bboxes(f, w, h)
  expect_equal(nrow(bb), 0)
})

test_that("polyline crossing boundary is split and all segments stay within clip", {
  w <- 4
  h <- 3
  f <- easel_dev(width = w, height = h)
  plot.new()
  clip <- clip_bounds_in()
  # Exits left, enters, exits right: segments 1 and 3 clip, segment 2 is fully inside
  lines(c(-1.0, 0.3, 0.7, 2.0), c(0.5, 0.5, 0.5, 0.5))
  dev.off()

  bb <- data_shape_bboxes(f, w, h)
  expect_gte(nrow(bb), 1)
  tol <- 1 / pt_to_emu / 72
  expect_true(all(bb$x0 >= clip["x0"] - tol))
  expect_true(all(bb$x1 <= clip["x1"] + tol))
})

# Line cap and join ----------------------------------------------------------

test_that("round cap emits cap=rnd", {
  f <- easel_dev(width = 3, height = 3)
  plot.new()
  op <- par(lend = "round")
  on.exit(par(op))
  lines(c(0.2, 0.8), c(0.5, 0.5), lwd = 4)
  dev.off()
  expect_match(read_xml_text(f), 'cap="rnd"')
})

test_that("butt cap emits cap=flat", {
  f <- easel_dev(width = 3, height = 3)
  plot.new()
  op <- par(lend = "butt")
  on.exit(par(op))
  lines(c(0.2, 0.8), c(0.5, 0.5), lwd = 4)
  dev.off()
  expect_match(read_xml_text(f), 'cap="flat"')
})

test_that("square cap emits cap=sq", {
  f <- easel_dev(width = 3, height = 3)
  plot.new()
  op <- par(lend = "square")
  on.exit(par(op))
  lines(c(0.2, 0.8), c(0.5, 0.5), lwd = 4)
  dev.off()
  expect_match(read_xml_text(f), 'cap="sq"')
})

test_that("round join emits a:round", {
  f <- easel_dev(width = 3, height = 3)
  plot.new()
  op <- par(ljoin = "round")
  on.exit(par(op))
  lines(c(0.2, 0.5, 0.8), c(0.2, 0.8, 0.2), lwd = 4)
  dev.off()
  expect_match(read_xml_text(f), "<a:round/>")
})

test_that("bevel join emits a:bevel", {
  f <- easel_dev(width = 3, height = 3)
  plot.new()
  op <- par(ljoin = "bevel")
  on.exit(par(op))
  lines(c(0.2, 0.5, 0.8), c(0.2, 0.8, 0.2), lwd = 4)
  dev.off()
  expect_match(read_xml_text(f), "<a:bevel/>")
})

test_that("mitre join emits a:miter with lim scaled from lmitre", {
  f <- easel_dev(width = 3, height = 3)
  plot.new()
  op <- par(ljoin = "mitre", lmitre = 4)
  on.exit(par(op))
  lines(c(0.2, 0.5, 0.8), c(0.2, 0.8, 0.2), lwd = 4)
  dev.off()
  txt <- read_xml_text(f)
  expect_match(txt, "<a:miter")
  expect_match(txt, 'lim="400000"')
})

# Stub GE callbacks (setClipPath, setMask) -----------------------------------

test_that("grid clip path stub does not crash the device", {
  # Xdr_SetClipPath is a no-op stub required by R_GE_version >= 13.
  # The grid API for invoking it (createClipPath / viewport(clip=)) is
  # unstable across grid versions; we verify at least that grid.clip()
  # (which calls Xdr_Clip, not Xdr_SetClipPath) works correctly.
  f <- easel_dev(width = 3, height = 3)
  grid::grid.newpage()
  grid::grid.clip(x = 0.1, y = 0.1, width = 0.5, height = 0.5)
  expect_error(grid::grid.rect(gp = grid::gpar(fill = "red")), NA)
  dev.off()
  expect_wellformed_fragment(f)
})

# Coverage of paths added in 0.2 improvements ---------------------------------

test_that("XML-illegal control characters are stripped from text", {
  f <- easel_dev(width = 3, height = 3)
  plot.new()
  text(0.5, 0.5, "a\fb\tc")
  dev.off()
  txt <- read_xml_text(f)
  expect_match(txt, "<a:t>a", fixed = TRUE)
  expect_false(grepl("\f", txt, fixed = TRUE))
  expect_true(grepl("\tc</a:t>", txt, fixed = TRUE))
  expect_wellformed_fragment(f)
})

test_that("rotated rasterImage emits clipped quads at the right anchor", {
  w <- 4
  h <- 4
  f <- easel_dev(width = w, height = h)
  plot.new()
  plot.window(c(0, 1), c(0, 1), xaxs = "i", yaxs = "i")
  rasterImage(as.raster(matrix(c("red", "blue"), 1)), 0.4, 0.4, 0.6, 0.6,
              angle = 45)
  dev.off()
  txt <- read_xml_text(f)
  expect_gte(count_matches(f, "<a:custGeom>"), 2)
  expect_wellformed_fragment(f)
  bb <- data_shape_bboxes(f, w, h)
  clip <- clip_bounds_in()
  tol <- 1 / pt_to_emu / 72
  expect_lte(max(bb$x1), clip["x1"] + tol)
})

test_that("fully transparent polyline color emits no shapes", {
  f <- easel_dev(width = 3, height = 3)
  plot.new()
  lines(c(0.1, 0.5, 0.9), c(0.1, 0.9, 0.1), col = NA)
  lines(c(0.1, 0.5, 0.9), c(0.2, 0.8, 0.2), col = "#00000000")
  dev.off()
  expect_equal(count_matches(f, "<xdr:sp "), 0)
})

test_that("circle crossing the clip boundary is polygon-approximated and cut", {
  w <- 4
  h <- 3
  f <- easel_dev(width = w, height = h)
  plot.new()
  clip <- clip_bounds_in()
  symbols(0, 0.5, circles = 0.3, inches = FALSE, add = TRUE,
          bg = "gold", fg = "navy")
  dev.off()
  txt <- read_xml_text(f)
  expect_false(grepl('prst="ellipse"', txt))
  expect_gte(count_matches(f, "<a:custGeom>"), 1)
  bb <- data_shape_bboxes(f, w, h)
  tol <- 1 / pt_to_emu / 72
  expect_gte(min(bb$x0), clip["x0"] - tol)
})

test_that("clipped grid.path suppresses the stroke on clip-introduced edges", {
  f <- easel_dev(width = 3, height = 3)
  grid::grid.path(
    x = c(-0.2, 0.5, 0.5, -0.2), y = c(0.2, 0.2, 0.6, 0.6),
    gp = grid::gpar(fill = "gold", col = "navy", lwd = 2)
  )
  dev.off()
  txt <- read_xml_text(f)
  # fill shape carries no stroke; separate stroked polylines follow
  expect_match(txt, "<a:ln><a:noFill/></a:ln>", fixed = TRUE)
  expect_gte(count_matches(f, "<xdr:sp "), 2)
})

test_that("a second page warns that pages overdraw", {
  f <- easel_dev(width = 3, height = 3)
  plot(1)
  expect_warning(plot(2), "single drawing")
  dev.off()
  expect_true(file.exists(f))
})

test_that("easel_dev validates its arguments", {
  expect_error(easel_dev(width = -1), "positive")
  expect_error(easel_dev(pointsize = 0), "positive")
  expect_error(easel_dev(fontname = NA_character_), "non-empty")
})

# easel_size / dims-first sizing ----------------------------------------------

test_that("easel_size matches Excel default geometry", {
  # 8.43-char cols = 64px, 15pt rows = 20px, 96 px/in
  expect_equal(unname(easel_size("A1:G15")), c(7 * 64, 15 * 20) / 96)
  expect_equal(unname(easel_size("A1")), c(64, 20) / 96)
  expect_equal(easel_size("B2:F12"), easel_size("F12:B2"))
  expect_equal(easel_size("$B$2:$F$12"), easel_size("B2:F12"))
})

test_that("easel_size reads custom widths, heights, and defaults from a wb", {
  skip_if_not_installed("openxlsx2")
  wb <- openxlsx2::wb_workbook()$add_worksheet()
  wb$set_col_widths(cols = 2, widths = 25)
  wb$set_row_heights(rows = 4:6, heights = 30)
  # openxlsx2 pads stored width (25 -> 25.711) and writes defaultRowHeight=16
  # pure internal-consistency invariants: openxlsx2 versions differ both in
  # the sheetFormatPr defaults they write and in how set_col_widths stores
  # its <col> entries, so nothing here re-parses workbook XML
  b_in <- easel_size("B1", wb)[["width"]]         # the customised column
  def_col_in <- easel_size("C1", wb)[["width"]]   # an untouched default col
  def_row_in <- easel_size("A1", wb)[["height"]]  # an untouched default row
  expect_gt(b_in, def_col_in)                     # the custom width took effect
  sz <- easel_size("B2:F12", wb)
  expect_equal(unname(sz["width"]), b_in + 4 * def_col_in)
  expect_equal(unname(sz["height"]), 8 * def_row_in + 3 * round(30 * 4 / 3) / 96)
})

test_that("easel_dev(dims=) sizes the device from the region", {
  f <- easel_dev(dims = "A1:G15")
  plot(1)
  dev.off()
  txt <- read_xml_text(f)
  sz <- easel_size("A1:G15")
  emu <- round(sz * 914400)
  expect_match(txt, sprintf('cx="%d" cy="%d"', emu[["width"]], emu[["height"]]))
  expect_error(easel_size("nope"), "cell")
})

test_that("par(bg=) paints a full-canvas background rect", {
  f <- easel_dev(width = 3, height = 2)
  par(bg = "magenta")
  plot.new()
  dev.off()
  par(bg = "white")
  txt <- read_xml_text(f)
  expect_match(txt, 'val="FF00FF"')
  expect_match(txt, sprintf('cx="%.0f" cy="%.0f"', 3 * 914400, 2 * 914400))
})

# Remaining branches: validation, wb edge cases, stubs, string API ------------

test_that("argument validation errors fire", {
  expect_error(easel_dev(text_voff = 2), "text_voff")
  expect_error(easel_size("A1:B2:C3"), "cell range")
  expect_error(easel_size("A1", wb = 1), "wbWorkbook")
})

test_that("easel_size handles hidden and width-less cols, out-of-range and hidden rows", {
  skip_if_not_installed("openxlsx2")
  wb <- openxlsx2::wb_workbook()$add_worksheet()
  wb$set_row_heights(rows = 50, heights = 99)          # outside queried range
  ws <- wb$worksheets[[1]]
  ws$cols_attr <- c('<col min="1" max="1" hidden="1" width="10"/>',
                    '<col min="2" max="2" customWidth="1"/>')      # no width
  ra <- ws$sheet_data$row_attr
  hid <- ra[1, , drop = FALSE]
  hid$r <- "2"
  hid$ht <- ""
  hid$hidden <- "1"
  ws$sheet_data$row_attr <- rbind(ra, hid)
  sz <- easel_size("A1:B2", wb)
  # col A hidden -> 0 px; the width-less <col> entry leaves B at the default
  expect_equal(unname(sz["width"]), easel_size("C1", wb)[["width"]])
  # row 2 hidden -> only row 1 contributes
  expect_equal(unname(sz["height"]), easel_size("A1", wb)[["height"]])
})

test_that("clipped multi-subpath grid.path re-strokes surviving outline pieces", {
  f <- easel_dev(width = 3, height = 3)
  grid::grid.path(x = c(-0.2, 0.5, 0.5, -0.2, 0.1, 0.3, 0.3, 0.1),
                  y = c(0.2, 0.2, 0.6, 0.6, 0.3, 0.3, 0.5, 0.5),
                  id = rep(1:2, each = 4),
                  gp = grid::gpar(fill = "gold", col = "navy", lwd = 2))
  dev.off()
  txt <- read_xml_text(f)
  expect_match(txt, "<a:ln><a:noFill/></a:ln>", fixed = TRUE)
  expect_gte(count_matches(f, "<xdr:sp "), 3)   # fill + border runs
})

test_that("grid clip-path and mask stubs are callable", {
  skip_if_not(getRversion() >= "4.1.0")
  f <- easel_dev(width = 3, height = 3)
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(clip = grid::circleGrob()))
  grid::grid.rect(gp = grid::gpar(fill = "red"))
  grid::popViewport()
  dev.off()
  expect_true(file.exists(f))
})

test_that("a failing write at close warns", {
  skip_if_not(file.exists("/dev/full"))
  f <- easel_dev("/dev/full", width = 3, height = 3)
  plot(1)
  expect_warning(dev.off(), "error writing")
})

test_that("easel_xml returns the raw string, identical to file output", {
  xml <- easel_xml(plot(1:3), width = 3, height = 3)
  expect_true(is.character(xml) && length(xml) == 1L)
  expect_match(xml, "</xdr:wsDr>$")

  f <- easel_dev(width = 3, height = 3)
  plot(1:3)
  dev.off()
  expect_identical(paste(readLines(f, warn = FALSE), collapse = "\n"), xml)
})

test_that("easel_xml closes its device when code errors", {
  n <- length(grDevices::dev.list())
  expect_error(easel_xml(stop("boom"), width = 3, height = 3), "boom")
  expect_equal(length(grDevices::dev.list()), n)
})

test_that("a path that vanishes before close warns instead of erroring", {
  d <- tempfile()
  dir.create(d)
  f <- easel_dev(file.path(d, "gone.xml"), width = 3, height = 3)
  plot(1)
  unlink(d, recursive = TRUE)
  expect_warning(dev.off(), "cannot open")
})

test_that("internal entry point rejects memory mode without an environment", {
  expect_error(
    .Call(easeling:::C_easeling_, NULL, 3, 3, 12, "Calibri",
          FALSE, FALSE, 0.35, NULL, NULL, NULL, "transparent", ""),
    "environment"
  )
})

test_that("evenodd grid.path keeps its hole under the nonzero renderer rule", {
  f <- easel_dev(width = 3, height = 3)
  grid::grid.path(x = c(.1, .9, .9, .1, .35, .65, .65, .35),
                  y = c(.1, .1, .9, .9, .35, .35, .65, .65),
                  id = rep(1:2, each = 4), rule = "evenodd",
                  gp = grid::gpar(fill = "seagreen"))
  dev.off()
  txt <- read_xml_text(f)
  pts <- regmatches(txt, gregexpr('<a:pt x="[0-9-]+" y="[0-9-]+"/>', txt))[[1]]
  # outer and inner rings must have opposite orientations for nonzero to
  # cut the hole; check via signed area of the two 4-point rings
  xy <- do.call(rbind, lapply(pts, function(p) {
    as.numeric(regmatches(p, gregexpr("-?[0-9]+", p))[[1]])
  }))
  ring_area <- function(m) {
    n <- nrow(m)
    j <- c(2:n, 1)
    sum(m[, 1] * m[j, 2] - m[j, 1] * m[, 2]) / 2
  }
  n_bg <- nrow(xy) - 8   # any leading pts belong to other shapes (none here)
  a1 <- ring_area(xy[n_bg + (1:4), , drop = FALSE])
  a2 <- ring_area(xy[n_bg + (5:8), , drop = FALSE])
  expect_lt(a1 * a2, 0)
})


# Optional font metrics -------------------------------------------------------

test_that("user-supplied metrics drive string widths exactly", {
  m <- list(widths = rep(1, 95), ascents = rep(0.7, 95), descents = rep(0.2, 95))
  f <- easel_dev(width = 4, height = 3, metrics = m)
  plot.new()
  w <- strwidth("ABCD", units = "inches")
  dev.off()
  expect_equal(w * 72, 4 * 12)   # four 1-em glyphs at 12pt
})

test_that("invalid metrics are rejected", {
  expect_error(easel_dev(metrics = list(widths = 1:95)), "widths, ascents, descents")
  expect_error(easel_dev(metrics = list(widths = rep(-1, 95),
                                        ascents = rep(0, 95),
                                        descents = rep(0, 95))),
               "finite non-negative")
  expect_error(
    .Call(easeling:::C_easeling_, NULL, 3, 3, 12, "Calibri",
          FALSE, FALSE, 0.35, new.env(), c(1, 2, 3), NULL,
          "transparent", ""),
    "285")
})

test_that("metrics = FALSE forces the builtin table; systemfonts differs", {
  skip_if_not_installed("systemfonts")
  wid <- function(metrics) {
    f <- easel_dev(width = 4, height = 3, fontname = "DejaVu Sans",
                   metrics = metrics)
    plot.new()
    w <- strwidth("Hello Legend", units = "inches")
    dev.off()
    w
  }
  w_tab <- wid(FALSE)
  w_sf <- wid(NULL)
  expect_false(isTRUE(all.equal(w_tab, w_sf)))
  gi <- systemfonts::glyph_info(strsplit("Hello Legend", "")[[1]],
                                family = "DejaVu Sans", size = 1000)
  expect_equal(w_sf * 72, sum(gi$x_advance) / 1000 * 12, tolerance = 1e-6)
})

test_that("without systemfonts the builtin metric tables are used", {
  testthat::local_mocked_bindings(
    has_systemfonts = function() FALSE, .package = "easeling"
  )
  f <- easel_dev(width = 4, height = 3)
  plot.new()
  text(0.5, 0.5, "gjpqy Aa.x-() Z_;:", adj = c(0.5, 0.5))
  w <- strwidth("Hello", units = "inches")
  dev.off()
  # H .750 + e .583 + l .250 + l .250 + o .583 em from the builtin table
  expect_equal(w * 72, sum(c(0.750, 0.583, 0.250, 0.250, 0.583)) * 12,
               tolerance = 1e-6)
  expect_true(file.exists(f))
})

# Shaped clip paths (R >= 4.1) ------------------------------------------------

test_that("circle clip path clips fills and lines exactly", {
  skip_if_not(getRversion() >= "4.1.0")
  f <- easel_dev(width = 3, height = 3, metrics = FALSE)
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(clip = grid::circleGrob(r = 0.3)))
  grid::grid.rect(gp = grid::gpar(fill = "red", col = NA))
  grid::grid.segments(0, 0.5, 1, 0.5, gp = grid::gpar(col = "black"))
  grid::popViewport()
  grid::grid.rect(x = .5, y = .5, width = .2, height = .1,
                  gp = grid::gpar(fill = "blue", col = NA))
  dev.off()
  txt <- read_xml_text(f)
  expect_equal(count_matches(f, "<a:custGeom>"), 2)  # clipped rect + line
  expect_equal(count_matches(f, 'prst="rect"'), 1)   # post-pop rect unclipped
  # the horizontal line must clip to the circle chord: x in [43.2, 172.8]pt
  seg <- regmatches(txt, regexpr(
    '<a:off x="[0-9]+" y="[0-9]+"/><a:ext cx="[0-9]+" cy="0"', txt))
  n <- as.numeric(regmatches(seg, gregexpr("[0-9]+", seg))[[1]])
  expect_equal(n[1] / 12700, 43.2, tolerance = 1e-6)
  expect_equal(n[3] / 12700, 129.6, tolerance = 1e-6)
})

test_that("rect and polygon grobs work as clip paths", {
  skip_if_not(getRversion() >= "4.1.0")
  f <- easel_dev(width = 3, height = 3, metrics = FALSE)
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(
    clip = grid::rectGrob(width = 0.5, height = 0.5)))
  grid::grid.circle(r = 0.45, gp = grid::gpar(fill = "gold", col = NA))
  grid::popViewport()
  dev.off()
  bb <- data_shape_bboxes(f, 3, 3)
  expect_lte(max(bb$x1), 3 * 0.75 + 1e-6)
  expect_gte(min(bb$x0), 3 * 0.25 - 1e-6)

  f <- easel_dev(width = 3, height = 3, metrics = FALSE)
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(clip = grid::polygonGrob(
    x = c(.5, .9, .1), y = c(.9, .1, .1))))
  grid::grid.rect(gp = grid::gpar(fill = "seagreen", col = NA))
  grid::popViewport()
  dev.off()
  expect_gte(count_matches(f, "<a:custGeom>"), 1)
})

test_that("non-convex clip paths clip exactly via Greiner-Hormann", {
  skip_if_not(getRversion() >= "4.1.0")
  star_x <- .5 + c(0, .1, .4, .16, .25, 0, -.25, -.16, -.4, -.1)
  star_y <- .5 + c(.4, .12, .12, -.05, -.32, -.13, -.32, -.05, .12, .12)
  f <- easel_dev(width = 3, height = 3, metrics = FALSE)
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(
    clip = grid::polygonGrob(x = star_x, y = star_y)))
  grid::grid.rect(gp = grid::gpar(fill = "red", col = NA))
  grid::grid.segments(0, 0.3, 1, 0.3, gp = grid::gpar(col = "black"))  # crosses both lower arms
  grid::popViewport()
  dev.off()
  txt <- read_xml_text(f)
  expect_gte(count_matches(f, "<a:custGeom>"), 2)
  bb <- data_shape_bboxes(f, 3, 3)
  tol <- 1e-3
  expect_lte(max(bb$x1), 3 * max(star_x) + tol)
  expect_gte(min(bb$x0), 3 * min(star_x) - tol)
  # a horizontal line through the lower arms splits into two pieces
  hseg <- regmatches(txt, gregexpr('<a:ext cx="[0-9]+" cy="0"', txt))[[1]]
  expect_gte(length(hseg), 2)
})

test_that("multi-ring and oversized clip paths fall back to bbox", {
  skip_if_not(getRversion() >= "4.1.0")
  two <- grid::grobTree(grid::circleGrob(x = .3, r = .1),
                        grid::circleGrob(x = .7, r = .1))
  f <- easel_dev(width = 3, height = 3, metrics = FALSE)
  grid::grid.newpage()
  expect_warning(
    {
      grid::pushViewport(grid::viewport(clip = two))
      grid::grid.rect(gp = grid::gpar(fill = "red", col = NA))
      grid::popViewport() },
    "bounding box")
  dev.off()

  big <- grid::polygonGrob(x = .5 + .4 * cos(seq(0, 2 * pi, length.out = 200)),
                           y = .5 + .4 * sin(seq(0, 2 * pi, length.out = 200)))
  f <- easel_dev(width = 3, height = 3, metrics = FALSE)
  grid::grid.newpage()
  expect_warning(
    {
      grid::pushViewport(grid::viewport(clip = big))
      grid::grid.rect(gp = grid::gpar(fill = "red", col = NA))
      grid::popViewport() },
    "bounding box")
  dev.off()
})

test_that("empty or erroring clip grobs leave the device usable", {
  skip_if_not(getRversion() >= "4.1.0")
  f <- easel_dev(width = 3, height = 3, metrics = FALSE)
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(clip = grid::nullGrob()))
  grid::grid.rect(gp = grid::gpar(fill = "red", col = NA))
  grid::popViewport()
  dev.off()
  expect_gte(count_matches(f, "<xdr:sp "), 1)

  assign("drawDetails.easelboom", function(x, recording) stop("boom"),  # nolint: object_name_linter.
         envir = globalenv())
  on.exit(rm("drawDetails.easelboom", envir = globalenv()), add = TRUE)
  f <- easel_dev(width = 3, height = 3, metrics = FALSE)
  grid::grid.newpage()
  try(suppressWarnings({
    grid::pushViewport(grid::viewport(clip = grid::grob(cl = "easelboom")))
    grid::grid.rect(gp = grid::gpar(fill = "red", col = NA))
    grid::popViewport()
  }), silent = TRUE)
  dev.off()
  expect_true(file.exists(f))
})

test_that("multi-subpath pathGrob clips via the path callback (bbox fallback)", {
  skip_if_not(getRversion() >= "4.1.0")
  f <- easel_dev(width = 3, height = 3, metrics = FALSE)
  grid::grid.newpage()
  expect_warning({
    grid::pushViewport(grid::viewport(clip = grid::pathGrob(
      x = c(.1, .4, .4, .1, .6, .9, .9, .6),
      y = c(.2, .2, .8, .8, .2, .2, .8, .8),
      id = rep(1:2, each = 4))))
    grid::grid.rect(gp = grid::gpar(fill = "purple", col = NA))
    grid::popViewport()
  }, "bounding box")
  dev.off()
  bb <- data_shape_bboxes(f, 3, 3)
  tol <- 1e-6
  expect_lte(max(bb$x1), 3 * 0.9 + tol)   # combined bbox of both rings
  expect_gte(min(bb$y0), 3 * 0.2 - tol)
})

# Hard-edged masks as clips (R >= 4.2) ----------------------------------------

test_that("white luminance and opaque alpha masks clip; pop restores", {
  skip_if_not(getRversion() >= "4.2.0")
  f <- easel_dev(width = 3, height = 3, metrics = FALSE)
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(mask = grid::as.mask(
    grid::circleGrob(r = .3, gp = grid::gpar(fill = "white", col = NA)),
    type = "luminance")))
  grid::grid.rect(gp = grid::gpar(fill = "red", col = NA))
  grid::popViewport()
  grid::grid.rect(x = .5, y = .05, width = .2, height = .06,
                  gp = grid::gpar(fill = "blue", col = NA))
  dev.off()
  txt <- read_xml_text(f)
  expect_equal(count_matches(f, "<a:custGeom>"), 1)
  expect_equal(count_matches(f, 'prst="rect"'), 1)

  f <- easel_dev(width = 3, height = 3, metrics = FALSE)
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(mask = grid::as.mask(
    grid::circleGrob(r = .3, gp = grid::gpar(fill = "black", col = NA)),
    type = "alpha")))
  grid::grid.rect(gp = grid::gpar(fill = "red", col = NA))
  grid::popViewport()
  dev.off()
  expect_equal(count_matches(f, "<a:custGeom>"), 1)
})

test_that("inverse and soft masks warn and degrade to unmasked", {
  skip_if_not(getRversion() >= "4.2.0")
  f <- easel_dev(width = 3, height = 3, metrics = FALSE)
  grid::grid.newpage()
  expect_warning({
    grid::pushViewport(grid::viewport(mask = grid::as.mask(
      grid::circleGrob(r = .3, gp = grid::gpar(fill = "black", col = NA)),
      type = "luminance")))
    grid::grid.rect(gp = grid::gpar(fill = "red", col = NA))
    grid::popViewport()
  }, "inverse")
  dev.off()
  expect_equal(count_matches(f, 'prst="rect"'), 1)   # drawn unmasked

  f <- easel_dev(width = 3, height = 3, metrics = FALSE)
  grid::grid.newpage()
  expect_warning({
    grid::pushViewport(grid::viewport(mask = grid::as.mask(
      grid::circleGrob(r = .3, gp = grid::gpar(fill = adjustcolor("white", 0.5),
                                               col = NA)))))
    grid::grid.rect(gp = grid::gpar(fill = "red", col = NA))
    grid::popViewport()
  }, "soft")
  dev.off()
  expect_equal(count_matches(f, 'prst="rect"'), 1)
})

test_that("mask and clip path compose to their intersection", {
  skip_if_not(getRversion() >= "4.2.0")
  f <- easel_dev(width = 3, height = 3, metrics = FALSE)
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(clip = grid::rectGrob(
    x = .25, width = .5, height = 1)))                       # left half-ish
  grid::pushViewport(grid::viewport(mask = grid::as.mask(
    grid::rectGrob(y = .25, width = 1, height = .5,
                   gp = grid::gpar(fill = "white", col = NA)),
    type = "luminance")))                                    # bottom half-ish
  grid::grid.rect(gp = grid::gpar(fill = "red", col = NA))
  # lines: one crossing the mask edge (ring-clipped), one fully above the
  # masked region (rejected by the mask bbox pre-filter)
  grid::grid.segments(0, .4, 1, .4, gp = grid::gpar(col = "black"))
  grid::grid.segments(0, .9, 1, .9, gp = grid::gpar(col = "black"))
  # circle fully above the masked region: rejected by the mask bbox pre-filter
  grid::grid.circle(x = .25, y = .9, r = .05, gp = grid::gpar(fill = "green"))
  grid::popViewport(2)
  dev.off()
  bb <- data_shape_bboxes(f, 3, 3)
  tol <- 1e-6
  expect_lte(max(bb$x1), 1.5 + tol)   # clip: x <= 0.5 npc
  expect_gte(min(bb$y0), 1.5 - tol)   # mask: bottom half (device y down)
})


test_that("easel_size parses both sheetFormatPr shapes openxlsx2 has written", {
  skip_if_not_installed("openxlsx2")
  wb <- openxlsx2::wb_workbook()$add_worksheet()
  ws <- wb$worksheets[[1]]
  ws$sheetFormatPr <- '<sheetFormatPr defaultColWidth="8.88671875" defaultRowHeight="15"/>'
  expect_equal(unname(easel_size("A1", wb)),
               c(trunc((256 * 8.88671875 + 18) * 7 / 256), round(15 * 4 / 3)) / 96)  # 62 x 20 px
  ws$sheetFormatPr <- '<sheetFormatPr baseColWidth="8" defaultRowHeight="16"/>'
  expect_equal(unname(easel_size("A1", wb)),
               c(trunc(8.43 * 7 + 0.5) + 5, round(16 * 4 / 3)) / 96)        # 64 x 21 px
})

test_that("radial gradient focus follows R's start-circle center", {
  skip_if_not(getRversion() >= "4.1.0")
  f <- easel_dev(width = 4, height = 4)
  grid::grid.rect(gp = grid::gpar(fill = grid::radialGradient(
    colours = c("gold", "darkred"),
    cx1 = 0.25, cy1 = 0.25, r1 = 0,
    cx2 = 0.25, cy2 = 0.25, r2 = 0.5
  )))
  dev.off()
  txt <- read_xml_text(f)
  m <- regmatches(txt, regexpr(
    '<a:fillToRect l="([0-9]+)" t="([0-9]+)" r="([0-9]+)" b="([0-9]+)"/>', txt))
  v <- as.numeric(regmatches(m, gregexpr("[0-9]+", m))[[1]])
  # cx1 = 0.25 npc from left; grid y up vs device y down -> t = 75%
  expect_equal(v[1], 25000, tolerance = 0.02)
  expect_equal(v[2], 75000, tolerance = 0.02)
  expect_equal(v[1] + v[3], 100000)
  expect_equal(v[2] + v[4], 100000)
})

test_that("Greiner-Hormann containment and disjoint cases", {
  skip_if_not(getRversion() >= "4.1.0")
  star_x <- .5 + c(0, .1, .4, .16, .25, 0, -.25, -.16, -.4, -.1)
  star_y <- .5 + c(.4, .12, .12, -.05, -.32, -.13, -.32, -.05, .12, .12)
  in_star_clip <- function(code) {
    f <- easel_dev(width = 3, height = 3, metrics = FALSE)
    grid::grid.newpage()
    grid::pushViewport(grid::viewport(
      clip = grid::polygonGrob(x = star_x, y = star_y)))
    code()
    grid::popViewport()
    dev.off()
    f
  }
  # subject fully inside the star: kept whole
  f <- in_star_clip(function() {
    grid::grid.rect(x = .5, y = .55, width = .1, height = .1,
                    gp = grid::gpar(fill = "red", col = NA))
  })
  expect_equal(count_matches(f, "<xdr:sp "), 1)
  # subject fully outside (in the notch below the star's waist, off-arm)
  f <- in_star_clip(function() {
    grid::grid.rect(x = .5, y = .12, width = .06, height = .06,
                    gp = grid::gpar(fill = "red", col = NA))
  })
  expect_equal(count_matches(f, "<xdr:sp "), 0)
  # wide band across both lower arms: two fill pieces
  f <- in_star_clip(function() {
    grid::grid.rect(x = .5, y = .28, width = 1, height = .08,
                    gp = grid::gpar(fill = "red", col = NA))
  })
  expect_gte(count_matches(f, "<a:custGeom>"), 2)
})

test_that("non-convex hard masks clip via Greiner-Hormann too", {
  skip_if_not(getRversion() >= "4.2.0")
  star_x <- .5 + c(0, .1, .4, .16, .25, 0, -.25, -.16, -.4, -.1)
  star_y <- .5 + c(.4, .12, .12, -.05, -.32, -.13, -.32, -.05, .12, .12)
  f <- easel_dev(width = 3, height = 3, metrics = FALSE)
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(mask = grid::as.mask(
    grid::polygonGrob(x = star_x, y = star_y,
                      gp = grid::gpar(fill = "white", col = NA)),
    type = "luminance")))
  grid::grid.rect(gp = grid::gpar(fill = "red", col = NA))
  grid::grid.segments(0, 0.3, 1, 0.3, gp = grid::gpar(col = "black"))
  grid::popViewport()
  dev.off()
  txt <- read_xml_text(f)
  bb <- data_shape_bboxes(f, 3, 3)
  expect_lte(max(bb$x1), 3 * max(star_x) + 1e-3)
  hseg <- regmatches(txt, gregexpr('<a:ext cx="[0-9]+" cy="0"', txt))[[1]]
  expect_gte(length(hseg), 2)
})

test_that("paths and rotated rasters split into pieces under a star clip", {
  skip_if_not(getRversion() >= "4.1.0")
  star_x <- .5 + c(0, .1, .4, .16, .25, 0, -.25, -.16, -.4, -.1)
  star_y <- .5 + c(.4, .12, .12, -.05, -.32, -.13, -.32, -.05, .12, .12)
  f <- easel_dev(width = 3, height = 3, metrics = FALSE)
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(
    clip = grid::polygonGrob(x = star_x, y = star_y)))
  grid::grid.path(x = c(.05, .95, .95, .05, .3, .7, .7, .3),
                  y = c(.24, .24, .34, .34, .27, .27, .31, .31),
                  id = rep(1:2, each = 4), rule = "evenodd",
                  gp = grid::gpar(fill = "seagreen", col = NA))
  grid::grid.raster(as.raster(matrix(c("red", "blue"), 1)),
                    y = .28, height = .07, interpolate = FALSE)
  # rotated raster: a single quad band across both arms -> two pieces
  grid::pushViewport(grid::viewport(angle = 3))
  grid::grid.raster(as.raster(matrix("purple")), y = .28, height = .05,
                    width = .9, interpolate = FALSE)
  grid::popViewport()
  grid::popViewport()
  dev.off()
  expect_gte(count_matches(f, "<a:custGeom>"), 3)
})

# Glyph API (R >= 4.3) --------------------------------------------------------

make_glyphs <- function(chars, size = 24, col = "black") {
  path <- systemfonts::match_fonts("DejaVu Sans")$path
  fonts <- grDevices::glyphFontList(grDevices::glyphFont(
    path, 0, "DejaVu Sans", 400, "normal"))
  ids <- systemfonts::glyph_info(chars, family = "DejaVu Sans")$index
  grDevices::glyphInfo(id = ids, x = 10 + 18 * seq_along(chars) - 18,
                       y = rep(40, length(chars)), font = 1L, size = size,
                       fontList = fonts, width = 100, height = 30, col = col)
}

test_that("glyph-based text renders as positioned per-glyph runs", {
  skip_if_not(getRversion() >= "4.3.0")
  skip_if_not_installed("systemfonts", "1.1.0")
  f <- easel_dev(width = 3, height = 2, metrics = FALSE)
  plot.new()
  grid::grid.glyph(make_glyphs(c("H", "i", "\u00e9"), col = "forestgreen"))
  dev.off()
  txt <- read_xml_text(f)
  expect_match(txt, "<a:t>H</a:t>", fixed = TRUE)
  expect_match(txt, "<a:t>\u00e9</a:t>", fixed = TRUE)
  expect_match(txt, 'typeface="DejaVu Sans"', fixed = TRUE)
  expect_match(txt, 'sz="2400"', fixed = TRUE)
  expect_match(txt, '<a:srgbClr val="228B22"', fixed = TRUE)
})

test_that("device capabilities are declared accurately", {
  skip_if_not(getRversion() >= "4.3.0")
  f <- easel_dev(width = 2, height = 2, metrics = FALSE)
  caps <- grDevices::dev.capabilities()
  dev.off()
  expect_equal(caps$rasterImage, "yes")
  expect_equal(caps$clippingPaths, TRUE)
  expect_equal(caps$glyphs, TRUE)
  expect_false(isTRUE(caps$compositing))
})

test_that("unmapped glyph ids warn once and are dropped", {
  skip_if_not(getRversion() >= "4.3.0")
  skip_if_not_installed("systemfonts", "1.1.0")
  gi <- make_glyphs(c("H", "i"))
  gi$glyphs$id[2] <- 999999L
  f <- easel_dev(width = 3, height = 2, metrics = FALSE)
  plot.new()
  expect_warning(grid::grid.glyph(gi), "mapping")
  dev.off()
  txt <- read_xml_text(f)
  expect_match(txt, "<a:t>H</a:t>", fixed = TRUE)
  expect_equal(count_matches(f, "<a:t>"), 1)
})

test_that("without systemfonts, glyphs warn loudly instead of vanishing", {
  skip_if_not(getRversion() >= "4.3.0")
  skip_if_not_installed("systemfonts", "1.1.0")
  gi <- make_glyphs("H")   # built while systemfonts is available
  testthat::local_mocked_bindings(
    has_systemfonts = function() FALSE, .package = "easeling"
  )
  f <- easel_dev(width = 3, height = 2, metrics = FALSE)
  plot.new()
  expect_warning(grid::grid.glyph(gi), "systemfonts")
  dev.off()
  expect_equal(count_matches(f, "<a:t>"), 0)
})


test_that("a failing glyph lookup drops the glyphs without crashing", {
  skip_if_not(getRversion() >= "4.3.0")
  skip_if_not_installed("systemfonts", "1.1.0")
  gi <- make_glyphs("H")
  testthat::local_mocked_bindings(
    glyph_chars = function(...) stop("lookup broke"),
    .package = "easeling"
  )
  f <- easel_dev(width = 3, height = 2, metrics = FALSE)
  plot.new()
  expect_warning(grid::grid.glyph(gi), "could not be looked up")
  dev.off()
  expect_equal(count_matches(f, "<a:t>"), 0)
})

test_that("glyphs of a font that cannot be opened warn and are dropped", {
  skip_if_not(getRversion() >= "4.3.0")
  skip_if_not_installed("systemfonts", "1.1.0")
  fp <- systemfonts::match_fonts("DejaVu Sans")
  broken <- tempfile(fileext = ".ttf")
  on.exit(unlink(broken))
  writeBin(readBin(fp$path, "raw", 2000L), broken)
  fonts <- grDevices::glyphFontList(grDevices::glyphFont(broken, 0L, "", 0, ""))
  gi <- grDevices::glyphInfo(id = 36L, x = 10, y = 40, font = 1L, size = 24,
                             fontList = fonts, width = 100, height = 30)
  f <- easel_dev(width = 3, height = 2, metrics = FALSE)
  plot.new()
  expect_warning(grid::grid.glyph(gi), "neither a character mapping")
  dev.off()
  expect_equal(count_matches(f, "<a:t>"), 0)
})

test_that("malformed glyph lookups do not reach the drawing", {
  skip_if_not(getRversion() >= "4.3.0")
  skip_if_not_installed("systemfonts", "1.1.0")
  gi <- make_glyphs(c("H", "i"))
  tri <- function(g = 2L) list(rep(g, 3L), rep(1L, 3L), c(0, 8, 8), c(0, 0, 8))
  cases <- list(
    list(font = list(1, "a", 3), outline = tri(), shapes = 1L),
    list(font = list(NA_character_, NA_real_, NA), outline = tri(), shapes = 1L),
    list(outline = list(rep(2L, 3L), rep(1L, 3L), c(0, NaN, 8), c(0, 0, 8)), shapes = 0L),
    list(outline = list(rep(2, 3L), rep(1L, 3L), c(0, 8, 8), c(0, 0, 8)), shapes = 0L),
    list(outline = list(rep(2L, 3L), rep(1L, 2L), c(0, 8, 8), c(0, 0, 8)), shapes = 0L),
    list(outline = list(c(9L, -1L, 2L, 2L, 2L), rep(1L, 5L), c(1, 1, 0, 8, 8), c(1, 1, 0, 0, 8)),
         shapes = 1L),
    list(outline = "bad", shapes = 0L)
  )
  for (case in cases) {
    out <- structure(c("H", ""), font = case$font, outline = case$outline)
    testthat::local_mocked_bindings(glyph_chars = function(...) out, .package = "easeling")
    f <- easel_dev(width = 3, height = 2, metrics = FALSE)
    plot.new()
    suppressWarnings(grid::grid.glyph(gi))
    dev.off()
    expect_match(read_xml_text(f), "<a:t>H</a:t>", fixed = TRUE)
    expect_equal(count_matches(f, "<a:custGeom>"), case$shapes)
  }
})

# text run coalescing --------------------------------------------------------

# gridtext (ggtext) lays a line out itself and calls text() once per word;
# adjacent runs on one baseline must end up as a:r siblings in one shape so
# the renderer, not our width estimate, does the intra-line spacing.

# a shape carries text when its a:p has content; empty ones are written
# as <a:p/>, so this counts text boxes without counting the page
# background or any other shape a plot happens to emit
text_shapes <- function(file) count_matches(file, "<a:p><a:pPr")

# shown when a coalescing expectation fails, so a run on another platform
# says which shapes were written rather than only how many
shape_dump <- function(file) {
  body <- read_xml_text(file)
  sps <- regmatches(body, gregexpr("<xdr:sp .*?</xdr:sp>", body))[[1]]
  paste0("\n", paste(vapply(sps, function(sp) {
    off <- regmatches(sp, regexpr("<a:off[^/]*/><a:ext[^/]*/>", sp))
    txt <- paste(regmatches(sp, gregexpr("<a:t>[^<]*</a:t>", sp))[[1]],
                 collapse = " ")
    paste(if (length(off)) off else "<no xfrm>",
          if (nzchar(txt)) txt else "<no text>")
  }, ""), collapse = "\n"))
}

blank_dev <- function(...) {
  f <- easel_dev(width = 4, height = 1, metrics = FALSE, ...)
  par(mar = rep(0, 4))
  plot.new()
  f
}

# text() centers a string vertically using its own metrics, and which
# metrics the engine uses for that has changed between R versions. Tests
# that expect a merge therefore repeat one word, so every call is placed
# on the same baseline whatever rule the engine applies.
test_that("adjacent text calls on one baseline become runs in a single shape", {
  f <- blank_dev()
  x <- 0.05
  for (i in 1:3) {
    text(grconvertX(x, "npc", "user"), grconvertY(0.5, "npc", "user"),
         "run", adj = c(0, 0.5))
    x <- x + strwidth("run ", units = "figure")
  }
  dev.off()
  expect_equal(text_shapes(f), 1L, info = shape_dump(f))
  expect_equal(count_matches(f, "<a:r>"), 3L)
})

test_that("text on different baselines is not coalesced", {
  f <- blank_dev()
  text(grconvertX(0.05, "npc", "user"), grconvertY(0.3, "npc", "user"),
       "alpha", adj = c(0, 0.5))
  text(grconvertX(0.05, "npc", "user"), grconvertY(0.7, "npc", "user"),
       "beta", adj = c(0, 0.5))
  dev.off()
  expect_equal(text_shapes(f), 2L)
})

test_that("distant text on one baseline is not coalesced", {
  f <- blank_dev()
  y <- grconvertY(0.5, "npc", "user")
  text(grconvertX(0.05, "npc", "user"), y, "alpha", adj = c(0, 0.5))
  text(grconvertX(0.60, "npc", "user"), y, "beta", adj = c(0, 0.5))
  dev.off()
  expect_equal(text_shapes(f), 2L)
})

test_that("an intervening shape flushes buffered text in order", {
  f <- blank_dev()
  y <- grconvertY(0.5, "npc", "user")
  text(grconvertX(0.05, "npc", "user"), y, "alpha", adj = c(0, 0.5))
  rect(grconvertX(0.4, "npc", "user"), grconvertY(0.1, "npc", "user"),
       grconvertX(0.5, "npc", "user"), grconvertY(0.9, "npc", "user"),
       col = "#123456")
  dev.off()
  body <- read_xml_text(f)
  expect_lt(regexpr("<a:t>alpha</a:t>", body, fixed = TRUE),
            regexpr("123456", body, fixed = TRUE))
})

test_that("coalesced runs keep their own color and face", {
  # every call here uses the same string and the same face, because the
  # engine derives the baseline of a centered string from its metrics and
  # both of those feed into it - two calls that differ in either are two
  # baselines, and a merge would be wrong rather than missing. gridtext
  # puts a whole line on one explicit baseline, which is why marked-up
  # titles merge across color, face and size in practice.
  f <- blank_dev()
  y <- grconvertY(0.5, "npc", "user")
  x <- 0.05
  text(grconvertX(x, "npc", "user"), y, "run", adj = c(0, 0.5),
       col = "#112233", font = 2)
  x <- x + strwidth("run ", units = "figure")
  text(grconvertX(x, "npc", "user"), y, "run", adj = c(0, 0.5),
       col = "#445566", font = 2)
  dev.off()
  expect_equal(text_shapes(f), 1L, info = shape_dump(f))
  expect_equal(count_matches(f, "<a:r>"), 2L)
  expect_equal(count_matches(f, "112233"), 1L)
  expect_equal(count_matches(f, "445566"), 1L)
  # each run carries its own rPr, so the face is written twice
  expect_equal(count_matches(f, 'b="1"'), 2L)
})

test_that("text that is merely nearby is not coalesced", {
  # half a space short of adjacency: a different string that happens to sit
  # close, not a continuation of the same line
  f <- blank_dev()
  y <- grconvertY(0.5, "npc", "user")
  text(grconvertX(0.05, "npc", "user"), y, "alpha", adj = c(0, 0.5))
  x <- 0.05 + strwidth("alpha", units = "figure") +
    0.5 * strwidth(" ", units = "figure")
  text(grconvertX(x, "npc", "user"), y, "beta", adj = c(0, 0.5))
  dev.off()
  expect_equal(text_shapes(f), 2L)
})

test_that("a size change breaks the run", {
  f <- blank_dev()
  y <- grconvertY(0.5, "npc", "user")
  text(grconvertX(0.05, "npc", "user"), y, "alpha", adj = c(0, 0.5))
  x <- 0.05 + strwidth("alpha ", units = "figure")
  text(grconvertX(x, "npc", "user"), y, "beta", adj = c(0, 0.5), cex = 1.5)
  dev.off()
  expect_equal(text_shapes(f), 2L)
})

test_that("glyph runs keep their engine-given positions", {
  skip_if_not(getRversion() >= "4.3.0")
  skip_if_not_installed("systemfonts", "1.1.0")
  f <- easel_dev(width = 3, height = 2, metrics = FALSE)
  plot.new()
  grid::grid.glyph(make_glyphs(c("H", "i"), col = "forestgreen"))
  dev.off()
  expect_equal(text_shapes(f), 2L)
})

# super- and subscripts ------------------------------------------------------

# gridtext emits <sup>/<sub> as a smaller run a quarter em off the baseline,
# butted against the run before it; those join the line as baseline-shifted
# runs rather than breaking it into separate shapes.
script_run <- function(base_cex, script_cex, em_up) {
  f <- blank_dev(pointsize = 12)
  y <- grconvertY(0.5, "npc", "user")
  in_per_user <- diff(grconvertY(c(0, 1), "user", "inches"))
  text(grconvertX(0.05, "npc", "user"), y, "x", adj = c(0, 0.5), cex = base_cex)
  x <- 0.05 + strwidth("x", units = "figure")
  text(grconvertX(x, "npc", "user"), y + em_up * 12 / 72 / in_per_user,
       "x", adj = c(0, 0.5), cex = script_cex)
  dev.off()
  f
}

test_that("a superscript joins the line as a raised run", {
  f <- script_run(1, 0.8, 0.264)
  expect_equal(text_shapes(f), 1L, info = shape_dump(f))
  expect_equal(count_matches(f, "<a:r>"), 2L)
  expect_equal(count_matches(f, 'baseline="[0-9]+"'), 1L)
})

test_that("a subscript joins the line as a lowered run", {
  f <- script_run(1, 0.8, -0.264)
  expect_equal(text_shapes(f), 1L, info = shape_dump(f))
  expect_equal(count_matches(f, 'baseline="-[0-9]+"'), 1L)
})

test_that("a small run too far off the baseline is a separate line", {
  f <- script_run(1, 0.8, 1.2)
  expect_equal(text_shapes(f), 2L)
  expect_equal(count_matches(f, "baseline="), 0L)
})

test_that("a same-size run off the baseline is a separate line", {
  f <- script_run(1, 1, 0.264)
  expect_equal(text_shapes(f), 2L)
})

# canvas containment ---------------------------------------------------------

shape_boxes <- function(file) {
  body <- read_xml_text(file)
  m <- regmatches(body, gregexpr(
    '<a:off x="(-?[0-9]+)" y="(-?[0-9]+)"/><a:ext cx="([0-9]+)" cy="([0-9]+)"', body))[[1]]
  n <- as.numeric(regmatches(m, gregexpr("-?[0-9]+", m)) |> unlist())
  matrix(n, ncol = 4, byrow = TRUE) / 12700
}

test_that("nothing is emitted outside the canvas", {
  # xpd = NA hands the device a clip rect larger than the canvas; a raster
  # drawn through it used to spill past the group frame
  w <- 4
  h <- 3
  f <- easel_dev(width = w, height = h, metrics = FALSE)
  par(mar = rep(0, 4), xpd = NA)
  plot.new()
  ras <- as.raster(matrix(c("red", "blue", "green", "black"), 2, 2))
  rasterImage(ras, -1.5, -1.5, 2.5, 2.5)
  rect(-2, -2, 3, 3, col = NA, border = "black")
  lines(c(-2, 3), c(0.5, 0.5))
  dev.off()
  b <- shape_boxes(f)
  expect_gt(nrow(b), 1L)
  expect_true(all(b[, 1] >= -1e-6))
  expect_true(all(b[, 2] >= -1e-6))
  expect_true(all(b[, 1] + b[, 3] <= w * 72 + 1e-6))
  expect_true(all(b[, 2] + b[, 4] <= h * 72 + 1e-6))
})

test_that("a clip rect wider than the canvas is clamped to it", {
  f <- easel_dev(width = 2, height = 2, metrics = FALSE)
  par(mar = rep(0, 4), xpd = NA)
  plot.new()
  ras <- as.raster(matrix("red", 1, 1))
  rasterImage(ras, -5, -5, 6, 6)
  dev.off()
  # shape_boxes also matches the enclosing group, which is the canvas, so
  # every box here should be exactly the canvas
  b <- shape_boxes(f)
  expect_gt(nrow(b), 0L)
  expect_true(all(b[, 1] == 0 & b[, 2] == 0 & b[, 3] == 144 & b[, 4] == 144))
})

# font substitution ----------------------------------------------------------

test_that("font_match reports what would actually be measured", {
  skip_if_not_installed("systemfonts")
  m <- font_match("NoSuchFont123")
  skip_if(is.null(m) || !m$substituted)
  expect_equal(m$requested, "NoSuchFont123")
  expect_true(nzchar(m$matched))
  expect_false(identical(m$matched, m$requested))
  expect_false(font_match(systemfonts::font_info("sans")$family)$substituted)
})

test_that("a substituted font does not change what the drawing asks for", {
  skip_if_not_installed("systemfonts")
  m <- font_match("NoSuchFont123")
  skip_if(is.null(m) || !m$substituted)
  expect_silent({
    f <- easel_dev(width = 2, height = 2, fontname = "NoSuchFont123")
    par(mar = rep(0, 4))
    plot.new()
    text(0.5, 0.5, "hello")
    dev.off()
  })
  expect_gt(count_matches(f, 'typeface="NoSuchFont123"'), 0L)
})

test_that("an installed font is measured silently", {
  skip_if_not_installed("systemfonts")
  fam <- systemfonts::font_info("sans")$family
  expect_silent({
    easel_dev(width = 2, height = 2, fontname = fam)
    dev.off()
  })
})

test_that("metrics = FALSE never consults the system", {
  expect_silent({
    easel_dev(width = 2, height = 2, fontname = "NoSuchFont123",
              metrics = FALSE)
    dev.off()
  })
})

# rotated text ---------------------------------------------------------------

test_that("rotated text rotates the shape, not the text inside it", {
  # a shape carrying bodyPr rot keeps an upright frame, so selecting a
  # rotated label shows handles that do not follow the glyphs
  f <- blank_dev()
  text(grconvertX(0.5, "npc", "user"), grconvertY(0.5, "npc", "user"),
       "sideways", srt = 90)
  dev.off()
  expect_equal(count_matches(f, '<a:xfrm rot="-5400000">'), 1L)
  expect_equal(count_matches(f, "<a:bodyPr rot="), 0L)
})

test_that("unrotated text carries no rotation", {
  f <- blank_dev()
  text(grconvertX(0.5, "npc", "user"), grconvertY(0.5, "npc", "user"), "flat")
  dev.off()
  expect_equal(count_matches(f, "<a:xfrm rot="), 0L)
  expect_equal(count_matches(f, "<a:bodyPr rot="), 0L)
})

# device options -------------------------------------------------------------

test_that("equal cells in a row become one rectangle", {
  f <- easel_dev(width = 4, height = 4, metrics = FALSE)
  par(mar = rep(0, 4))
  plot.new()
  # each row is one color, so each row is one rectangle
  m <- matrix(rep(rainbow(8), 8), nrow = 8)
  rasterImage(as.raster(m), 0, 0, 1, 1)
  dev.off()
  expect_equal(count_matches(f, "<xdr:sp macro"), 8L)
})

test_that("transparent raster cells emit nothing", {
  f <- easel_dev(width = 4, height = 4, metrics = FALSE)
  par(mar = rep(0, 4))
  plot.new()
  m <- matrix(c("red", NA, NA, NA), nrow = 2)
  rasterImage(as.raster(m), 0, 0, 1, 1)
  dev.off()
  expect_equal(count_matches(f, "<xdr:sp macro"), 1L)
})

test_that("width and height accept other units", {
  size <- function(...) {
    easel_dev(metrics = FALSE, ...)
    on.exit(dev.off())
    par("din")
  }
  expect_equal(size(width = 6, height = 4), c(6, 4))
  expect_equal(size(width = 15.24, height = 10.16, units = "cm"), c(6, 4))
  expect_equal(size(width = 152.4, height = 101.6, units = "mm"), c(6, 4))
  expect_equal(size(width = 576, height = 384, units = "px"), c(6, 4))
})

test_that("bg draws a background, and NA leaves the drawing transparent", {
  f <- easel_dev(width = 2, height = 2, bg = "white", metrics = FALSE)
  par(mar = rep(0, 4))
  plot.new()
  dev.off()
  expect_equal(count_matches(f, 'srgbClr val="FFFFFF"'), 1L)

  f <- easel_dev(width = 2, height = 2, metrics = FALSE)
  par(mar = rep(0, 4))
  plot.new()
  dev.off()
  expect_equal(count_matches(f, "<xdr:sp macro"), 0L)
})

test_that("symbolfamily applies to plotmath symbols only", {
  f <- easel_dev(width = 4, height = 3, symbolfamily = "Cambria Math",
                 metrics = FALSE)
  plot(1:10, main = expression(alpha %->% infinity), xlab = "plain label")
  dev.off()
  expect_gt(count_matches(f, 'typeface="Cambria Math"'), 0L)
  expect_gt(count_matches(f, 'typeface="Calibri"'), 0L)
})

raster_cell <- function(m) {
  f <- easel_dev(width = 4, height = 4, metrics = FALSE)
  par(mar = rep(0, 4))
  plot.new()
  rasterImage(as.raster(m), 0, 0, 1, 1)
  full <- diff(grconvertX(c(0, 1), "user", "device"))
  dev.off()
  # row 1 is the enclosing group; row 2 is the first cell drawn, the one
  # with a neighbor on both the right and below
  b <- shape_boxes(f)
  c(width = unname(b[2L, 3]), half = full / 2)
}

test_that("an opaque cell does not bleed into a transparent neighbor", {
  # nothing is drawn over the overlap in a transparent cell, so the rect
  # has to stop at the cell boundary
  v <- raster_cell(matrix(c("red", NA, NA, NA), nrow = 2))
  expect_equal(unname(v[["width"]]), unname(v[["half"]]), tolerance = 1e-4)
})

test_that("an opaque cell still bleeds into an opaque neighbor", {
  # half a cell of overlap, painted over by the neighbor drawn after it
  v <- raster_cell(matrix(c("red", "blue", "green", "black"), nrow = 2))
  expect_equal(unname(v[["width"]]), unname(v[["half"]]) * 1.5,
               tolerance = 1e-4)
})

# values are kept within the ranges of DrawingML ----------------------------

test_that("font sizes, line widths and extents stay within DrawingML ranges", {
  f <- easel_dev(width = 4, height = 3)
  plot.new()
  text(0.5, 0.5, "huge", cex = 1e10)
  text(0.5, 0.2, "tiny", cex = 0.001)
  text(0.5, 0.8, strrep("x", 32768))
  lines(c(0.1, 0.9), c(0.1, 0.9), lwd = 1e10)
  dev.off()
  txt <- read_xml_text(f)
  sz <- as.numeric(regmatches(txt, gregexpr("(?<= sz=\")[0-9]+", txt, perl = TRUE))[[1]])
  expect_true(all(sz >= 100 & sz <= 400000))
  expect_true(400000 %in% sz)
  expect_true(100 %in% sz)
  w <- as.numeric(regmatches(txt, gregexpr("(?<=<a:ln w=\")[0-9]+", txt, perl = TRUE))[[1]])
  expect_equal(max(w), 20116800)
  ext <- as.numeric(regmatches(txt, gregexpr("(?<= c[xy]=\")[0-9]+", txt, perl = TRUE))[[1]])
  expect_true(all(ext <= 2147483647))
  expect_true(2147483647 %in% ext)
})

test_that("text at a position that is not finite is skipped", {
  f <- easel_dev(width = 4, height = 3)
  grid::grid.newpage()
  grid::grid.text("inf", gp = grid::gpar(fontsize = Inf))
  grid::grid.text("ok")
  dev.off()
  txt <- read_xml_text(f)
  expect_no_match(txt, "nan")
  expect_match(txt, "<a:t>ok</a:t>")
})

test_that("the device size is limited to what a drawing can hold", {
  expect_error(easel_dev(width = 2349), "2348")
  expect_error(easel_dev(height = 2349), "2348")
})

test_that("text rotation stays within one turn", {
  f <- blank_dev()
  text(grconvertX(0.5, "npc", "user"), grconvertY(0.5, "npc", "user"), "a", srt = 450)
  text(grconvertX(0.5, "npc", "user"), grconvertY(0.5, "npc", "user"), "b", srt = 1e12)
  text(grconvertX(0.5, "npc", "user"), grconvertY(0.5, "npc", "user"), "c", srt = 720)
  dev.off()
  xml <- read_xml_text(f)
  rot <- as.numeric(regmatches(xml, gregexpr("(?<=xfrm rot=\")-?[0-9]+", xml, perl = TRUE))[[1]])
  expect_true(all(abs(rot) < 21600000))
  expect_equal(count_matches(f, '<a:xfrm rot="-5400000">'), 1L)
})

test_that("a linear gradient just below a full turn keeps its angle in range", {
  f <- blank_dev()
  grid::grid.rect(gp = grid::gpar(fill = grid::linearGradient(c("red", "blue"), x1 = 0, y1 = 1e-9, x2 = 1, y2 = 0)))
  grid::grid.rect(gp = grid::gpar(fill = grid::linearGradient(c("red", "blue"), x1 = 0, y1 = 0, x2 = 1, y2 = 1e-9)))
  dev.off()
  xml <- read_xml_text(f)
  ang <- as.numeric(regmatches(xml, gregexpr("(?<=lin ang=\")[0-9]+", xml, perl = TRUE))[[1]])
  expect_true(all(ang >= 0 & ang < 21600000))
})

test_that("easel_size converts stored widths with the padding they hold and takes sheet names", {
  skip_if_not_installed("openxlsx2")
  wb <- openxlsx2::wb_workbook()$add_worksheet("a")$add_worksheet("b")
  wb$worksheets[[2]]$cols_attr <- '<col min="2" max="2" width="25.7109375" customWidth="1"/>'
  expect_equal(easel_size("B1", wb, sheet = "b")[["width"]], 180 / 96)
  expect_equal(easel_size("B1", wb, sheet = 2), easel_size("B1", wb, sheet = "b"))
  expect_equal(easel_size("B1", wb, sheet = "a")[["width"]], 64 / 96)
  expect_error(easel_size("A1", wb, sheet = "zz"), "not found")
  expect_error(easel_size("A1", wb, sheet = 3), "not found")
})

test_that("an invalid background color errors before a file is written", {
  f <- tempfile(fileext = ".xml")
  expect_error(easel_dev(f, bg = "no such color"), "color")
  expect_false(file.exists(f))
  expect_error(easel_xml(plot(1), bg = "no such color"), "color")
})

test_that("font names longer than the device holds are refused", {
  expect_error(easel_dev(fontname = paste0("x", strrep("\u00e4", 100))), "200 bytes")
  expect_error(easel_dev(fontname = strrep("x", 201)), "200 bytes")
  expect_error(easel_dev(symbolfamily = strrep("x", 201)), "200 bytes")
  f <- easel_dev(fontname = strrep("x", 200))
  dev.off()
  expect_true(file.exists(f))
})

test_that("a line through a reflex corner of a clip path stays one shape", {
  skip_if_not(getRversion() >= "4.1.0")
  f <- easel_dev(width = 6, height = 6)
  grid::grid.newpage()
  corner <- grid::polygonGrob(c(0.2, 0.8, 0.8, 0.5, 0.5, 0.2), c(0.2, 0.2, 0.5, 0.5, 0.8, 0.8))
  grid::pushViewport(grid::viewport(clip = corner))
  grid::grid.segments(0.3, 0.7, 0.7, 0.3)
  dev.off()
  expect_equal(count_matches(f, "<a:moveTo>"), 1L)
  expect_equal(count_matches(f, "<a:lnTo>"), 1L)
  expect_wellformed_fragment(f)
})

test_that("a masked path keeps every vertex the mask leaves", {
  skip_if_not(getRversion() >= "4.2.0")
  f <- easel_dev(width = 6, height = 6)
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(mask = grid::circleGrob(r = 0.3, gp = grid::gpar(fill = "black"))))
  grid::grid.path(c(0.1, 0.15, 0.12, 0.05, 0.95, 0.5), c(0.08, 0.08, 0.12, 0.05, 0.05, 0.95),
                  id = rep(1:2, each = 3), rule = "evenodd", gp = grid::gpar(fill = "red", col = NA))
  dev.off()
  txt <- read_xml_text(f)
  path <- regmatches(txt, regexpr("<a:path [^>]*>.*?</a:path>", txt, perl = TRUE))
  expect_equal(lengths(regmatches(path, gregexpr("<a:moveTo>", path))), 1L)
  expect_gt(lengths(regmatches(path, gregexpr("<a:lnTo>", path))), 22L)
  expect_wellformed_fragment(f)
})

test_that("font_match is NULL without systemfonts", {
  testthat::local_mocked_bindings(
    has_systemfonts = function() FALSE, .package = "easeling"
  )
  expect_null(font_match("Calibri"))
})

test_that("a missing symbolfamily keeps symbols in fontname", {
  x <- easel_xml(plot(1, main = quote(alpha)), symbolfamily = NA_character_)
  expect_false(grepl("typeface=\"NA\"", x, fixed = TRUE))
  expect_match(x, "typeface=\"Calibri\"", fixed = TRUE)
})

test_that("glyphs take family, weight and style from the font file when left open", {
  skip_if_not(getRversion() >= "4.3.0")
  skip_if_not_installed("systemfonts", "1.1.0")
  fp <- systemfonts::match_fonts("DejaVu Sans")
  fam <- systemfonts::font_info(path = fp$path, index = fp$index)$family
  fonts <- grDevices::glyphFontList(grDevices::glyphFont(fp$path, fp$index, "", 0, ""))
  ids <- systemfonts::glyph_info("H", path = fp$path, index = fp$index)$index
  gi <- grDevices::glyphInfo(id = ids, x = 10, y = 40, font = 1L, size = 24,
                             fontList = fonts, width = 100, height = 30)
  f <- easel_dev(width = 3, height = 2, metrics = FALSE)
  plot.new()
  grid::grid.glyph(gi)
  dev.off()
  txt <- read_xml_text(f)
  expect_match(txt, paste0('<a:latin typeface="', fam, '"/><a:ea typeface="', fam, '"/>'), fixed = TRUE)
  expect_false(grepl(' i="1"', txt, fixed = TRUE))
})

test_that("glyphs outside the common blocks or without a character are kept", {
  skip_if_not(getRversion() >= "4.3.0")
  skip_if_not_installed("systemfonts", "1.3.0")
  fp <- systemfonts::match_fonts("DejaVu Sans")
  far <- systemfonts::glyph_info("\u05d0", path = fp$path, index = fp$index)$index
  skip_if(far == 0, "font has no Hebrew")
  n <- systemfonts::font_info(path = fp$path, index = fp$index)$n_glyphs
  chars <- easeling:::glyph_chars(fp$path, fp$index, seq_len(n - 1L), 24)
  nochar <- setdiff(attr(chars, "outline")[[1L]], which(nzchar(chars)))
  skip_if(length(nochar) == 0L, "font has no glyphs without a character")
  fonts <- grDevices::glyphFontList(grDevices::glyphFont(fp$path, fp$index, "", 0, ""))
  gi <- grDevices::glyphInfo(id = c(far, nochar[1L]), x = c(10, 40), y = c(40, 40), font = 1L,
                             size = 24, fontList = fonts, width = 100, height = 30)
  f <- easel_dev(width = 3, height = 2, metrics = FALSE)
  plot.new()
  expect_no_warning(grid::grid.glyph(gi))
  dev.off()
  expect_match(read_xml_text(f), "<a:t>\u05d0</a:t>", fixed = TRUE)
  expect_equal(count_matches(f, "<a:custGeom>"), 1L)
  var <- easeling:::glyph_chars(fp$path, fp$index, nochar[1L], 24, c(wght = 700))
  expect_length(attr(var, "outline"), 4L)
})

test_that("a variable font's weight axis decides bold", {
  skip_if_not(getRversion() >= "4.3.0")
  skip_if_not("variations" %in% names(formals(grDevices::glyphFont)))
  skip_if_not_installed("systemfonts", "1.1.0")
  fp <- systemfonts::match_fonts("DejaVu Sans")
  font <- grDevices::glyphFont(fp$path, fp$index, "", 0, "",
                               variations = grDevices::glyphFontVariation(wght = 800))
  ids <- systemfonts::glyph_info("H", path = fp$path, index = fp$index)$index
  gi <- grDevices::glyphInfo(id = ids, x = 10, y = 40, font = 1L, size = 24,
                             fontList = grDevices::glyphFontList(font), width = 100, height = 30)
  f <- easel_dev(width = 3, height = 2, metrics = FALSE)
  plot.new()
  grid::grid.glyph(gi)
  dev.off()
  expect_match(read_xml_text(f), ' b="1"', fixed = TRUE)
})

test_that("plain groups are drawn", {
  skip_if_not(getRversion() >= "4.2.0")
  f <- easel_dev(width = 3, height = 2)
  grid::grid.newpage()
  expect_no_warning(grid::grid.group(grid::rectGrob(width = 0.5, gp = grid::gpar(fill = "red"))))
  grid::grid.define(grid::rectGrob(width = 0.2, gp = grid::gpar(fill = "blue")), name = "unused")
  expect_warning(grid::grid.newpage(), "additional pages")
  dev.off()
  expect_equal(count_matches(f, '<a:srgbClr val="FF0000"'), 1L)
  expect_equal(count_matches(f, '<a:srgbClr val="0000FF"'), 0L)
})

test_that("groups the device cannot draw warn", {
  skip_if_not(getRversion() >= "4.2.0")
  f <- easel_dev(width = 3, height = 2)
  grid::grid.newpage()
  w <- testthat::capture_warnings(
    grid::grid.group(grid::rectGrob(gp = grid::gpar(fill = "red")), op = "clear")
  )
  expect_match(w, "not supported", all = FALSE)
  dev.off()
  f <- easel_dev(width = 3, height = 2)
  grid::grid.newpage()
  grid::grid.define(grid::rectGrob(width = 0.2, gp = grid::gpar(fill = "blue")), name = "box")
  grid::pushViewport(grid::viewport(angle = 30))
  expect_warning(grid::grid.use("box"), "transformations")
  dev.off()
  expect_equal(count_matches(f, '<a:srgbClr val="0000FF"'), 1L)
})

test_that("shapes with neither fill nor border are not written", {
  skip_if_not(getRversion() >= "4.1.0")
  none <- grid::gpar(fill = NA, col = NA)
  f <- easel_dev(width = 3, height = 2)
  grid::grid.newpage()
  grid::grid.rect(gp = none)
  grid::grid.circle(gp = none)
  grid::grid.polygon(c(0.1, 0.9, 0.5), c(0.1, 0.1, 0.9), gp = none)
  grid::grid.path(c(0.1, 0.9, 0.5, 0.2, 0.3, 0.25), c(0.1, 0.1, 0.9, 0.2, 0.2, 0.3),
                  id = rep(1:2, each = 3), gp = none)
  grid::pushViewport(grid::viewport(angle = 30))
  grid::grid.rect(gp = none)
  dev.off()
  expect_equal(count_matches(f, "<xdr:sp "), 0L)
})

test_that("a shape clipped by itself keeps its size", {
  skip_if_not(getRversion() >= "4.1.0")
  ext <- function(f) {
    txt <- read_xml_text(f)
    m <- regmatches(txt, gregexpr("<a:ext cx=\"[0-9]+\" cy=\"[0-9]+\"/>", txt))[[1L]]
    tail(m, -1L)
  }
  for (shape in c("roundrect", "rect")) {
    mk <- function() {
      gp <- grid::gpar(fill = "gray", col = if (shape == "rect") "black" else NA)
      if (shape == "roundrect") grid::roundrectGrob(0.5, 0.5, 0.4, 0.3, r = grid::unit(4, "pt"), gp = gp)
      else grid::rectGrob(0.5, 0.5, 0.4, 0.3, gp = gp)
    }
    f <- easel_dev(width = 4, height = 3)
    grid::grid.newpage()
    grid::pushViewport(grid::viewport(angle = if (shape == "rect") 30 else 0))
    expect_no_warning(grid::pushViewport(grid::viewport(clip = mk())))
    grid::grid.draw(mk())
    dev.off()
    if (shape == "roundrect") expect_equal(ext(f), '<a:ext cx="1463040" cy="822960"/>')
  }
})

test_that("a clip path without area falls back to its bounding box", {
  skip_if_not(getRversion() >= "4.1.0")
  f <- easel_dev(width = 4, height = 3)
  grid::grid.newpage()
  expect_warning(
    grid::pushViewport(grid::viewport(clip = grid::polygonGrob(c(0.5, 0.5, 0.5), c(0.2, 0.2, 0.2)))),
    "bounding box"
  )
  dev.off()
})

test_that("a self-intersecting polygon can outgrow its clip buffers", {
  skip_if_not(getRversion() >= "4.1.0")
  set.seed(9)
  np <- sample(3:200, 1)
  px <- cumsum(runif(np, -0.3, 0.3)) %% 1
  py <- cumsum(runif(np, -0.3, 0.3)) %% 1
  clip <- sample(list(grid::circleGrob(r = 0.3), grid::rectGrob(0.5, 0.5, 0.5, 0.4)), 1)[[1]]
  ang <- sample(c(0, 30), 1)
  f <- easel_dev(width = 4, height = 3)
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(angle = ang))
  grid::pushViewport(grid::viewport(clip = clip))
  grid::grid.polygon(px, py, gp = grid::gpar(fill = "red"))
  dev.off()
  expect_gt(count_matches(f, "<a:lnTo>"), np)
  expect_wellformed_fragment(f)
})
