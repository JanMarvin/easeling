#' Open a DrawingML graphics device for openxlsx2
#'
#' Draws directly to a standalone DrawingML XML file containing `xdr:sp`
#' shapes, suitable for `openxlsx2::wb_add_drawing(xml = file)`. No
#' dependency on Cairo, FreeType, fontconfig, or xml2.
#'
#' @param file Path of the XML file to write. Defaults to a temp file.
#'   For a plain string instead of a file, see [easel_xml()].
#' @param width,height Device size, in `units`.
#' @param units Unit for `width` and `height`: `"in"` (default), `"cm"`,
#'   `"mm"` or `"px"`. Pixels are 96 per inch, the value spreadsheet
#'   applications use. Ignored when `dims` is given, since a cell region
#'   already fixes the size.
#' @param pointsize Default font pointsize.
#' @param fontname Default font typeface (matches `openxlsx2::wb_add_font()`'s
#'   `name` argument), e.g. `"Calibri"`, `"Arial"`. Used whenever R itself
#'   doesn't request a specific family - i.e. whenever a plot's own
#'   `family`/`fontfamily` is unset or is one of R's generic aliases
#'   (`"sans"`, `"serif"`, `"mono"`, `"symbol"`, or `""`). If a plot sets an
#'   actual font name (e.g. `par(family = "Georgia")` or
#'   `theme_minimal(base_family = "Georgia")`), that takes priority over
#'   this default.
#' @param bg Background color drawn behind the plot. The default, `NA`,
#'   leaves the drawing transparent so the sheet shows through.
#' @param symbolfamily Typeface asked for on plotmath symbols. The glyphs
#'   are written as Unicode either way, so this only matters when
#'   `fontname` lacks them: `"Cambria Math"` is the usual choice on
#'   Windows. Empty (the default) keeps symbols in `fontname`.
#' @param underline,strikeout Apply underline/strikeout to all text on this
#'   device. Unlike `fontname`, these have no per-call R equivalent (base
#'   graphics has no underline/strikeout concept), so they're a device-wide
#'   setting.
#' @param dims Optionally, a cell range such as `"A1:G15"`. If given,
#'   `width` and `height` are ignored and computed from the region via
#'   [easel_size()], so the plot fills that region exactly when later
#'   anchored to the same `dims`.
#' @param wb,sheet Passed to [easel_size()] when `dims` is given: the
#'   `openxlsx2` workbook (and sheet, by name or index) to read actual column
#'   widths and row heights from.
#' @param text_voff Vertical text calibration in em: text boxes are
#'   center-anchored, and the baseline is placed `text_voff` em below the
#'   box center. The default `0.35` was calibrated against Excel's line
#'   layout for Calibri; LibreOffice's optimum is around 0.24, so text there
#'   sits ~0.1 em low. Increase to shift rendered text up, decrease to shift
#'   it down, if your spreadsheet application's line layout places it
#'   visibly off; see
#'   `system.file("examples", "calibrate_text.R", package = "easeling")`.
#' @param metrics Font metrics used for text layout (string widths,
#'   vertical centering, margins). `NULL` (default): use real metrics for
#'   `fontname` via the `systemfonts` package when it is installed,
#'   otherwise the built-in Calibri-like table. `FALSE`: always use the
#'   built-in table. Or a list with numeric components `widths`,
#'   `ascents`, `descents`, each of length 95 giving em fractions for the
#'   ASCII characters 32..126. Metrics only affect what R computes -
#'   rendering is always done by the spreadsheet application with the real
#'   font - but better metrics mean legend boxes, margins, and centering
#'   are sized for the text that will actually appear.
#'
#'   The machine writing the file need not have the font it will be opened
#'   with, and `systemfonts` substitutes without saying so; [font_match()]
#'   reports which font was measured. To get real metrics for a font this
#'   machine lacks, install a replacement built to match it (Carlito for
#'   Calibri, Liberation Sans for Arial, Liberation Serif for Times New
#'   Roman), point `systemfonts` at the actual file with
#'   `systemfonts::register_font("Calibri", plain = "calibri.ttf")` before
#'   opening the device, or pass the numbers in `metrics` yourself.
#'
#' @details
#' Text drawn glyph by glyph (R >= 4.3, as marquee does) needs the
#' systemfonts package. Each glyph becomes its own text run in the font
#' the glyph came from; glyphs without a character of their own, such as
#' stretched brackets in equations or joined and vertical forms, are drawn
#' as filled outlines (systemfonts >= 1.3.0, otherwise they are dropped with
#' a warning). Font variations other than weight have no
#' DrawingML equivalent. Groups are drawn where they are used; compositing
#' operators and group transformations are not supported.
#'
#' @return The output file path, invisibly.
#'
#' @useDynLib easeling, .registration=TRUE, .fixes="C_"
#' @export
#'
#' @examples
#' f <- easel_dev(width = 6, height = 4, fontname = "Georgia")
#' plot(1:10, (1:10)^2, type = "b")
#' dev.off()
easel_dev <- function(file = tempfile(fileext = ".xml"), width = 6, height = 6,
                     units = "in", pointsize = 12, fontname = "Calibri",
                     bg = NA, symbolfamily = "",
                     underline = FALSE, strikeout = FALSE,
                     dims = NULL, wb = NULL, sheet = 1, text_voff = 0.35,
                     metrics = NULL) {
  file <- path.expand(file[1L])
  easel_dev_impl(file, NULL, width = width, height = height, units = units,
                 metrics = metrics, bg = bg, symbolfamily = symbolfamily,
                 pointsize = pointsize, fontname = fontname,
                 underline = underline, strikeout = strikeout,
                 dims = dims, wb = wb, sheet = sheet, text_voff = text_voff)
}

easel_dev_impl <- function(file, env, width = 6, height = 6,
                     pointsize = 12, fontname = "Calibri",
                     underline = FALSE, strikeout = FALSE,
                     dims = NULL, wb = NULL, sheet = 1, text_voff = 0.35,
                     metrics = NULL, units = "in", bg = NA,
                     symbolfamily = "") {
  if (!is.null(dims)) {
    sz <- easel_size(dims, wb = wb, sheet = sheet)
    width <- sz[["width"]]
    height <- sz[["height"]]
    units <- "in"
  }
  units <- match.arg(units, c("in", "cm", "mm", "px"))
  scale <- switch(units, "in" = 1, "cm" = 1 / 2.54, "mm" = 1 / 25.4,
                  "px" = 1 / 96)
  width <- as.double(width[1L]) * scale
  height <- as.double(height[1L]) * scale
  pointsize <- as.double(pointsize[1L])
  if (!is.finite(width) || width <= 0 || !is.finite(height) || height <= 0)
    stop("'width' and 'height' must be positive")
  # drawing extents are limited to 2147483647 EMU, 914400 EMU per inch
  if (width > 2348 || height > 2348)
    stop("'width' and 'height' must be at most 2348 inches")
  if (!is.finite(pointsize) || pointsize <= 0)
    stop("'pointsize' must be positive")
  fontname <- enc2utf8(as.character(fontname[1L]))
  if (is.na(fontname) || !nzchar(fontname))
    stop("'fontname' must be a non-empty string")
  if (nchar(fontname, type = "bytes") > 200L)
    stop("'fontname' must be at most 200 bytes")
  text_voff <- as.double(text_voff[1L])
  if (!is.finite(text_voff) || abs(text_voff) > 1)
    stop("'text_voff' must be a finite value in [-1, 1]")
  bg <- if (length(bg) && !is.na(bg[1L])) as.character(bg[1L]) else "transparent"
  symbolfamily <- enc2utf8(as.character(symbolfamily[1L]))
  if (is.na(symbolfamily)) symbolfamily <- ""
  if (nchar(symbolfamily, type = "bytes") > 200L)
    stop("'symbolfamily' must be at most 200 bytes")
  invisible(.Call(C_easeling_, file, width, height, pointsize, fontname,
                  isTRUE(as.logical(underline[1L])),
                  isTRUE(as.logical(strikeout[1L])), text_voff, env,
                  resolve_metrics(metrics, fontname),
                  if (has_systemfonts()) glyph_chars, bg, symbolfamily))
  invisible(file)
}

#' Render plotting code straight to a DrawingML string
#'
#' Evaluates `code` on an in-memory easeling device and returns the
#' resulting drawing as a single character string - no file is involved.
#' The device is opened before and closed after `code`, also on error.
#'
#' @param code Plotting code; a braced block for multiple statements.
#'   Remember that ggplot2/tmap/lattice objects only draw when printed,
#'   so wrap them in `print()`.
#' @param ... Passed to [easel_dev()] (everything except `file`).
#'
#' @return The DrawingML as a length-one character vector, ready for
#'   `openxlsx2::wb_add_drawing(xml = )`.
#' @export
#'
#' @examples
#' xml <- easel_xml(plot(1:10), width = 4, height = 3)
easel_xml <- function(code, ...) {
  env <- new.env(parent = emptyenv())
  easel_dev_impl(NULL, env, ...)
  id <- grDevices::dev.cur()
  on.exit(if (id %in% grDevices::dev.list()) grDevices::dev.off(id),
          add = TRUE)
  code
  grDevices::dev.off(id)
  get("xml", envir = env, inherits = FALSE)
}

#' Compute the device size for a spreadsheet cell region
#'
#' Translates a cell range like `"A1:G15"` into a device size in inches, so
#' that a plot drawn at that size fills the region exactly when anchored to
#' the same `dims` - the dims-first workflow: pick the region, size the
#' device from it, then plot. Because the device is opened at the final
#' size, R lays out text, margins, and legends for that size; nothing needs
#' to be rescaled afterwards (DrawingML cannot rescale text in groups).
#'
#' Column widths and row heights are taken from `wb` when given, including
#' custom widths/heights and the sheet defaults stored in its
#' `sheetFormatPr`. Without `wb`, the usual spreadsheet defaults are assumed
#' (Calibri 11: 8.43 character column width = 64px, 15pt row height = 20px).
#' Stored widths are converted to pixels with the ECMA-376 formula for a
#' maximum digit width of 7px; workbooks with a different base font will be
#' off by the ratio of their digit widths.
#'
#' @param dims A cell range such as `"A1:G15"` (both corners inclusive).
#' @param wb Optionally, an `openxlsx2` workbook (`wbWorkbook`) to read the
#'   actual column widths and row heights from.
#' @param sheet Sheet name or index in `wb`. Default `1`.
#'
#' @return Named numeric vector `c(width = , height = )` in inches.
#' @export
#'
#' @examples
#' easel_size("A1:G15")
easel_size <- function(dims, wb = NULL, sheet = 1) {
  dims <- gsub("$", "", as.character(dims[1L]), fixed = TRUE)
  parts <- strsplit(dims, ":", fixed = TRUE)[[1L]]
  if (length(parts) == 1L) parts <- c(parts, parts)
  if (length(parts) != 2L)
    stop("'dims' must be a cell range like \"A1:G15\"")
  ref <- function(x) {
    m <- regmatches(x, regexec("^([A-Za-z]+)([0-9]+)$", x))[[1L]]
    if (length(m) != 3L) stop("invalid cell reference: ", x)
    letters <- utf8ToInt(toupper(m[2L])) - 64L
    col <- sum(letters * 26L^rev(seq_along(letters) - 1L))
    c(col = col, row = as.integer(m[3L]))
  }
  a <- ref(parts[1L])
  b <- ref(parts[2L])
  cols <- seq.int(min(a["col"], b["col"]), max(a["col"], b["col"]))
  rows <- seq.int(min(a["row"], b["row"]), max(a["row"], b["row"]))

  # stored widths (<col width>, defaultColWidth) already include the 5 px
  # cell padding (ECMA-376); a bare baseColWidth does not
  col_px <- rep(trunc(8.43 * 7 + 0.5) + 5, length(cols))
  row_ht <- rep(15, length(rows))

  if (!is.null(wb)) {
    if (!inherits(wb, "wbWorkbook"))
      stop("'wb' must be an openxlsx2 wbWorkbook")
    idx <- wb$validate_sheet(sheet)
    if (length(idx) != 1L || is.na(idx)) stop("'sheet' not found in 'wb'")
    ws <- wb$worksheets[[idx]]
    num_attr <- function(xml, attr) {
      m <- regmatches(xml, regexec(paste0(attr, "=\"([0-9.]+)\""), xml))[[1L]]
      if (length(m) == 2L) as.numeric(m[2L]) else NA_real_
    }
    fmt <- ws$sheetFormatPr
    if (length(fmt) == 1L && nzchar(fmt)) {
      v <- num_attr(fmt, "defaultColWidth")
      if (!is.na(v)) {
        col_px[] <- trunc((256 * v + 18) * 7 / 256)
      } else {
        base <- num_attr(fmt, "baseColWidth")
        if (!is.na(base)) col_px[] <- trunc((base + 0.43) * 7 + 0.5) + 5
      }
      v <- num_attr(fmt, "defaultRowHeight")
      if (!is.na(v)) row_ht[] <- v
    }
    for (cl in ws$cols_attr) {
      cmin <- num_attr(cl, "min")
      cmax <- num_attr(cl, "max")
      wdt <- num_attr(cl, "width")
      if (anyNA(c(cmin, cmax, wdt))) next
      hit <- cols >= cmin & cols <= cmax
      col_px[hit] <- if (grepl("hidden=\"(1|true)\"", cl)) 0 else trunc((256 * wdt + 18) * 7 / 256)
    }
    ra <- ws$sheet_data$row_attr
    if (is.data.frame(ra) && nrow(ra)) {
      r <- suppressWarnings(as.integer(ra$r))
      ht <- suppressWarnings(as.numeric(ra$ht))
      hid <- if ("hidden" %in% names(ra)) ra$hidden %in% c("1", "true") else FALSE
      for (i in seq_along(r)) {
        j <- match(r[i], rows)
        if (is.na(j)) next
        if (isTRUE(hid[i])) row_ht[j] <- 0
        else if (!is.na(ht[i])) row_ht[j] <- ht[i]
      }
    }
  }

  row_px <- round(row_ht * 4 / 3)
  c(width = sum(col_px) / 96, height = sum(row_px) / 96)
}



resolve_metrics <- function(metrics, fontname) {
  if (isFALSE(metrics)) return(NULL)
  if (!is.null(metrics)) {
    if (!is.list(metrics) ||
        !all(c("widths", "ascents", "descents") %in% names(metrics)))
      stop("'metrics' must be FALSE or a list with widths, ascents, descents")
    v <- c(as.double(metrics$widths), as.double(metrics$ascents),
           as.double(metrics$descents))
    if (length(v) != 285L || anyNA(v) || any(!is.finite(v)) || any(v < 0))
      stop("'metrics' components must be finite non-negative, length 95 each")
    return(v)
  }
  if (!has_systemfonts()) return(NULL)
  gi <- tryCatch(
    systemfonts::glyph_info(intToUtf8(32:126, multiple = TRUE),
                            family = fontname, size = 1000),
    error = function(e) NULL                                  # nocov
  )
  if (is.null(gi) || nrow(gi) != 95L) return(NULL)            # nocov
  bb <- do.call(rbind, gi$bbox)
  v <- c(gi$x_advance, pmax(bb[, "ymax"], 0), pmax(-bb[, "ymin"], 0)) / 1000
  if (anyNA(v) || any(!is.finite(v)) || any(v < 0)) return(NULL) # nocov
  v
}

has_systemfonts <- function() {
  requireNamespace("systemfonts", quietly = TRUE)
}

#' Which font is actually measured for a typeface
#'
#' The machine writing a drawing need not have the font the drawing will be
#' opened with. `systemfonts` substitutes without saying so, and the plot is
#' then laid out with one font's widths while the drawing asks the
#' spreadsheet application for another. Often that costs nothing, because
#' some substitutes exist to match: Carlito for Calibri, Liberation Sans for
#' Arial, Liberation Serif for Times New Roman. Others are unrelated fonts of
#' quite different width. The device does not check, so call this when a
#' drawing's layout looks wrong and you want to know which font produced it.
#'
#' @param fontname Typeface the drawing will name.
#' @return A list with `requested`, `matched` and `substituted`, or `NULL`
#'   when `systemfonts` is not installed.
#' @examples
#' font_match("Calibri")
#' @export
font_match <- function(fontname) {
  if (!has_systemfonts()) return(NULL)
  matched <- tryCatch(systemfonts::font_info(fontname, size = 1000)$family,
                      error = function(e) NULL)               # nocov
  if (length(matched) != 1L || is.na(matched)) return(NULL)   # nocov
  list(requested = fontname, matched = matched,
       substituted = !identical(tolower(matched), tolower(fontname)))
}


.glyph_cache <- new.env(parent = emptyenv())

# Map font-internal glyph ids back to characters using the font's cmap,
# queried through systemfonts, first over the common blocks and, once ids
# stay unknown, over the rest of the font. Ids without a character map to
# "" and come back as outlines (attribute "outline") with the font's family,
# weight and style (attribute "font"). Called from C during glyph rendering
# (R >= 4.3).
glyph_chars <- function(file, index, ids, size = 12, variation = NULL) {
  key <- paste0(file, "#", index)
  entry <- .glyph_cache[[key]]
  if (is.null(entry)) {
    cand <- c(32:126, 160:383, 913:1023, 1024:1279, 8192:8303, 8352:8399,
              8592:8703, 8704:8959)
    chars <- intToUtf8(cand, multiple = TRUE)
    gi <- tryCatch(
      systemfonts::glyph_info(chars, path = file, index = index),
      error = function(e) NULL
    )
    if (is.null(gi)) return(character(length(ids)))
    keep <- !is.na(gi$index) & gi$index > 0 & !duplicated(gi$index)
    map <- chars[keep]
    names(map) <- gi$index[keep]
    fi <- systemfonts::font_info(path = file, index = index)
    weights <- c(thin = 100, ultralight = 200, light = 300, normal = 400, medium = 500,
                 semibold = 600, bold = 700, ultrabold = 800, heavy = 900)
    weight <- unname(weights[as.character(fi$weight[1L])])
    entry <- list(map = map, cand = cand, full = FALSE,
                  font = list(fi$family[1L], weight, isTRUE(fi$italic[1L])))
  }
  out <- unname(entry$map[as.character(ids)])
  if (anyNA(out) && !entry$full) {
    rest <- setdiff(c(32:55295, 57344:65533, 119808:120831), entry$cand)
    chars <- intToUtf8(rest, multiple = TRUE)
    gi <- systemfonts::glyph_info(chars, path = file, index = index)
    keep <- !is.na(gi$index) & gi$index > 0 & !duplicated(gi$index) &
      !as.character(gi$index) %in% names(entry$map)
    more <- chars[keep]
    names(more) <- gi$index[keep]
    entry$map <- c(entry$map, more)
    entry$full <- TRUE
    out <- unname(entry$map[as.character(ids)])
  }
  .glyph_cache[[key]] <- entry
  out[is.na(out)] <- ""
  attr(out, "font") <- entry$font
  miss <- which(!nzchar(out))
  # outlines need systemfonts >= 1.3.0, otherwise the device drops these
  # glyphs with a warning; looked up by name, so that the package checks
  # also pass with older systemfonts
  if (length(miss) && utils::packageVersion("systemfonts") >= "1.3.0") {
    font_variation <- getExportedValue("systemfonts", "font_variation")
    glyph_outline <- getExportedValue("systemfonts", "glyph_outline")
    ol <- glyph_outline(ids[miss], path = file, index = index, size = size,
                        variation = do.call(font_variation, as.list(variation)))
    if (nrow(ol)) {
      attr(out, "outline") <- list(as.integer(miss[ol$glyph]), as.integer(ol$contour),
                                   as.double(ol$x), as.double(ol$y))
    }
  }
  out
}
