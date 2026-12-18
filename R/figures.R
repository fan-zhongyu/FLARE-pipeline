# Figures and the front page of a report bundle.
#
#   report/
#     index.html           the front page: what the run found, the figures,
#                          the factor table, where every file is
#     figures/
#       figures.json       the figures that were drawn, each with its title,
#                          its caption and the tables it is drawn from
#       loadings.png|pdf       traits x factors, the loadings as a heat map
#       factor_screen.png|pdf  every fitted factor against the noise threshold
#       factor_traits.png|pdf  the strongest traits of each factor
#       enrichment.png|pdf     the most enriched gene sets of each factor
#
# Everything here is drawn from the tables of the bundle and from nothing
# else, so the figures of a report can be drawn again from the report alone
# (`flare-run figures --report <dir>`), also for a report that was written
# before the pipeline drew figures. The driver draws them at the end of a
# run that has a report (finish_report in pipeline.R), unless the report
# already has the figures of this version. A figure shows what the tables
# hold: a column, the ratio of two columns (a loading by the unit of its
# trait, a screen statistic by its threshold) or the logarithm of a q value.
# Nothing is estimated here.
#
# Only factors that passed the noise screen are shown as factors. The screen
# figure is the exception: it shows every fitted factor, because which ones
# pass is what it is about.
#
# The figures are not listed in the manifest. A PDF carries the time it was
# written, and the manifest is what "the same run gives the same result" is
# tested on.

# Colours. Signed quantities take two hues that read as opposite, red for
# positive and blue for negative, around a neutral grey; a loading of exactly
# zero is left white, because a zero of FLARE means "this trait is not on
# this factor" and not "a small loading". Counts and strengths take one hue.
FIGURE_INK <- "#191919"
FIGURE_INK_2 <- "#666666"
FIGURE_GRID <- "#e7e7e7"
FIGURE_AXIS <- "#c2c2c2"
FIGURE_BLUE <- "#257de0"
FIGURE_RED <- "#ec4647"
FIGURE_MUTED <- "#9c9c9c"
FIGURE_NEUTRAL <- "#efefef"
figure_ramp <- function(n, positive) {
  stops <- if (positive) c(FIGURE_NEUTRAL, "#f6b3b3", FIGURE_RED, "#b22a2b", "#7c1415")
           else c(FIGURE_NEUTRAL, "#9dc8f7", "#338ced", "#1757ac", "#0e3d7e")
  grDevices::colorRampPalette(stops, space = "Lab")(n)
}
# Colour of signed values on a scale that ends at +-limit; zero is white.
signed_colours <- function(values, limit, steps = 100L) {
  positive <- figure_ramp(steps, TRUE)
  negative <- figure_ramp(steps, FALSE)
  step <- pmax(1L, pmin(steps, ceiling(abs(values) / limit * steps)))
  ifelse(values == 0 | is.na(values), "#ffffff", ifelse(values > 0, positive[step], negative[step]))
}

FIGURE_DPI <- 200L
# A picture of more pixels than this on a side cannot be opened as a device.
# A panel of many hundreds of traits gets a coarser picture instead of none.
FIGURE_MAX_PIXELS <- 30000L

# A label cut to `width` characters, with an ellipsis when something was cut.
short_label <- function(text, width) {
  text <- as.character(text)
  long <- !is.na(text) & nchar(text) > width
  text[long] <- paste0(substr(text[long], 1L, width - 1L), "\u2026")
  text
}

# A limit for a colour or length scale: the given quantile of the absolute
# non-zero values, rounded up to two significant digits.
scale_limit <- function(values, quantile = 1) {
  values <- abs(values[is.finite(values) & values != 0])
  if (!length(values)) return(1)
  limit <- as.numeric(stats::quantile(values, quantile, names = FALSE))
  digits <- 10^(floor(log10(limit)) - 1)
  ceiling(limit / digits - 1e-9) * digits
}

# Draws one figure as PNG and as PDF. `draw` paints on an open device of
# `width` x `height` inches.
draw_figure <- function(dir, name, width, height, draw) {
  files <- c(png = paste0(name, ".png"), pdf = paste0(name, ".pdf"))
  dpi <- as.integer(min(FIGURE_DPI, floor(FIGURE_MAX_PIXELS / max(width, height))))
  open <- list(
    png = function(file) grDevices::png(file, width = width, height = height, units = "in", res = dpi,
                                         type = "cairo", bg = "#ffffff"),
    pdf = function(file) grDevices::cairo_pdf(file, width = width, height = height, bg = "#ffffff"))
  for (kind in names(files)) {
    open[[kind]](file.path(dir, files[[kind]]))
    done <- tryCatch({
      graphics::par(family = "sans", fg = FIGURE_INK, col.axis = FIGURE_INK_2, col.lab = FIGURE_INK_2,
                    col.main = FIGURE_INK, xpd = NA, lend = "butt")
      draw()
      NULL
    }, error = function(e) e)
    grDevices::dev.off()
    if (inherits(done, "error")) {
      unlink(file.path(dir, files))
      stop(done)
    }
  }
  list(files = as.list(files), width_in = width, height_in = height, dpi = dpi)
}

# Title and subtitle of a figure, left-aligned at the top of the device. They
# are placed in inches from its top left corner, so that they sit at the same
# place whatever the layout of the panels below them.
FIGURE_HEAD <- 0.85                                   # inches the heading takes
figure_heading <- function(title, subtitle) {
  size <- graphics::par("din")
  x <- graphics::grconvertX(0.12 / size[[1L]], from = "ndc", to = "user")
  y <- graphics::grconvertY(1 - c(0.27, 0.56) / size[[2L]], from = "ndc", to = "user")
  graphics::text(x, y[[1L]], title, adj = c(0, 0.5), cex = 1.05, font = 2L, col = FIGURE_INK)
  graphics::text(x, y[[2L]], subtitle, adj = c(0, 0.5), cex = 0.8, col = FIGURE_INK_2)
}

# What the figures are drawn from: the tables of a report bundle.
read_report_tables <- function(report) {
  table <- function(file, ...) read_tsv(file.path(report, "tables", file), ...)
  factors <- table("factors.tsv", colClasses = c(factor = "character", top_traits = "character", label = "character",
                                                 label_basis = "character", verdict = "character"))
  traits <- table("traits.tsv", colClasses = c(trait = "character", name = "character"))
  loadings <- table("loadings.tsv", colClasses = c(trait = "character"))
  enrichment <- table("enrichment.tsv", colClasses = c(factor = "character", collection = "character",
                                                       gene_set = "character", genes = "character"))
  V <- as.matrix(loadings[, -1L, drop = FALSE])
  rownames(V) <- loadings$trait
  at <- match(loadings$trait, traits$trait)
  # Loadings on the scale the model was fitted on: the loading of a trait
  # divided by the fit unit of that trait (column fit_unit of traits.tsv). On
  # that scale the loadings of different traits can be compared; it is also
  # the scale the top traits of a factor are ranked on.
  V_fit <- V / traits$fit_unit[at]
  name <- ifelse(is.na(traits$name[at]) | !nzchar(traits$name[at]), loadings$trait, traits$name[at])
  list(factors = factors, traits = traits, V = V_fit, trait_name = stats::setNames(name, loadings$trait),
       enrichment = enrichment, passing = factors$factor[factors$pass_screen %in% TRUE])
}

# Figure 1: the loadings as a heat map ------------------------------------------

# Traits are ordered by the factor each one loads on most strongly, so that
# the traits of a factor stand together; within a factor from the most
# positive to the most negative loading. Traits with no loading come last.
loading_order <- function(V) {
  strongest <- apply(abs(V), 1L, function(row) if (any(row > 0)) which.max(row) else ncol(V) + 1L)
  own <- vapply(seq_len(nrow(V)), function(i) if (strongest[[i]] <= ncol(V)) V[i, strongest[[i]]] else 0, 0)
  order(strongest, -own, seq_len(nrow(V)))
}

figure_loadings <- function(dir, tables, run) {
  V <- tables$V[, tables$passing, drop = FALSE]
  V <- V[loading_order(V), , drop = FALSE]
  M <- nrow(V)
  K <- ncol(V)
  labels <- short_label(tables$trait_name[rownames(V)], 44L)
  limit <- scale_limit(V, 0.98)
  clipped <- any(abs(V) > limit)
  cell_w <- if (K <= 12L) 0.42 else if (K <= 30L) 0.3 else 0.24
  cell_h <- if (M <= 40L) 0.2 else 0.15
  text_in <- 0.085                                   # width of one character of a row label, in inches
  left <- max(nchar(labels)) * text_in * (if (M <= 40L) 1 else 0.86) + 0.25
  top <- FIGURE_HEAD + 0.35
  bottom <- 0.95
  right <- 0.35
  width <- max(left + K * cell_w + right, 5.2)
  height <- top + M * cell_h + bottom
  caption <- paste0(
    "Rows are the ", M, " traits of the fit, columns the ", K, " factor", if (K == 1L) "" else "s",
    " that passed the noise screen. Colour is the loading of the trait on the factor on the scale the model was fitted on ",
    "(the loading in loadings.tsv divided by the fit unit of the trait, column fit_unit of traits.tsv), where loadings of ",
    "different traits can be compared: red is positive, blue negative, ",
    "and a white cell is a loading of exactly zero (the trait is not on the factor). The colour scale ends at ",
    format(limit), if (clipped) "; larger loadings are drawn in the end colour" else "",
    ". Traits are ordered by the factor they load on most strongly.")
  made <- draw_figure(dir, "loadings", width, height, function() {
    graphics::par(mai = c(bottom, left, top, width - left - K * cell_w), xaxs = "i", yaxs = "i")
    graphics::plot.new()
    graphics::plot.window(xlim = c(0, K), ylim = c(M, 0))
    colours <- signed_colours(as.vector(V), limit)
    graphics::rect(rep(seq_len(K) - 1, each = M), rep(seq_len(M) - 1, K), rep(seq_len(K), each = M), rep(seq_len(M), K),
                   col = colours, border = "#ffffff", lwd = 0.6)
    graphics::rect(0, 0, K, M, border = FIGURE_AXIS, lwd = 0.6)
    row_cex <- if (M <= 40L) 0.8 else 0.66
    graphics::text(-0.25 * 0.24 / cell_w, seq_len(M) - 0.5, labels, adj = c(1, 0.5), cex = row_cex, col = FIGURE_INK)
    column_cex <- if (K <= 30L) 0.75 else 0.62
    graphics::text(seq_len(K) - 0.5, -0.45 * 0.15 / cell_h, colnames(V), adj = c(0.5, 0), cex = column_cex, col = FIGURE_INK_2)
    # the colour scale, below the cells
    steps <- 100L
    bar_w <- min(2.6, K * cell_w) / cell_w             # in units of cells
    bar_x <- seq(0, bar_w, length.out = 2L * steps + 1L)
    bar_y <- M + c(0.42, 0.58) / cell_h
    graphics::rect(bar_x[-length(bar_x)], bar_y[[1L]], bar_x[-1L], bar_y[[2L]],
                   col = c(rev(figure_ramp(steps, FALSE)), figure_ramp(steps, TRUE)), border = NA)
    ticks <- c(0, bar_w / 2, bar_w)
    tick_labels <- c(paste0(if (clipped) "\u2264 " else "", "\u2212", format(limit)), "0",
                     paste0(if (clipped) "\u2265 " else "", format(limit)))
    graphics::text(ticks, bar_y[[2L]] + 0.14 / cell_h, tick_labels, adj = c(0.5, 0.5), cex = 0.7, col = FIGURE_INK_2)
    graphics::text(bar_w + 0.12 / cell_w, mean(bar_y), "loading (white: exactly zero)", adj = c(0, 0.5), cex = 0.7, col = FIGURE_INK_2)
    figure_heading("Loadings of the traits on the factors",
                   paste0("Run ", run, ": ", M, " traits, ", K, " factor", if (K == 1L) "" else "s", " that passed the noise screen"))
  })
  c(list(name = "loadings", title = "Loadings of the traits on the factors", caption = caption,
         tables = list("tables/loadings.tsv", "tables/traits.tsv", "tables/factors.tsv")), made)
}

# Figure 2: every fitted factor against the noise threshold ---------------------

figure_screen <- function(dir, tables, run) {
  factors <- tables$factors
  K <- nrow(factors)
  ratio <- factors$screen_statistic / factors$screen_threshold
  pass <- factors$pass_screen %in% TRUE
  # A factor the fit left empty has a statistic of zero, which a logarithmic
  # axis cannot show: it gets no dot and is named as empty.
  empty <- !is.finite(ratio) | ratio <= 0
  low <- min(c(ratio[!empty], 1), na.rm = TRUE)
  high <- max(c(ratio, 1), na.rm = TRUE)
  xlim <- 10^c(floor(log10(low) - 0.05), ceiling(log10(high) + 0.05))
  row_h <- if (K <= 15L) 0.3 else 0.2
  left <- 0.9
  top <- FIGURE_HEAD + 0.35
  bottom <- 0.8
  width <- 6.4
  height <- top + K * row_h + bottom
  caption <- paste0(
    "Each row is one fitted factor. The dot is the screen statistic of the factor divided by the noise threshold of the run, ",
    "on a logarithmic axis; the vertical line at 1 is the threshold. A filled dot to the right of the line passed the ",
    "screen (", sum(pass), " of ", K, "), a hollow one did not",
    if (any(empty)) "; a factor that the fit left empty has no dot" else "",
    ". Only factors that passed are shown in the other figures and are to be read as factors.")
  made <- draw_figure(dir, "factor_screen", width, height, function() {
    graphics::par(mai = c(bottom, left, top, 0.9), xaxs = "i", yaxs = "i")
    graphics::plot.new()
    graphics::plot.window(xlim = log10(xlim), ylim = c(K + 0.5, 0.5))
    decades <- seq(log10(xlim[[1L]]), log10(xlim[[2L]]))
    graphics::segments(decades, 0.5, decades, K + 0.5, col = FIGURE_GRID, lwd = 0.8)
    graphics::segments(0, 0.5, 0, K + 0.5, col = FIGURE_INK_2, lwd = 1)
    graphics::text(0, 0.5 - 0.12 / row_h, "noise threshold", adj = c(0.5, 0), cex = 0.7, col = FIGURE_INK_2)
    drawn <- which(!empty)
    if (length(drawn)) {
      x <- log10(ratio[drawn])
      graphics::segments(rep(0, length(drawn)), drawn, x, drawn, col = ifelse(pass[drawn], FIGURE_BLUE, FIGURE_MUTED), lwd = 1.2)
      graphics::points(x, drawn, pch = 21, cex = 1.25, lwd = 1.4, col = ifelse(pass[drawn], FIGURE_BLUE, FIGURE_MUTED),
                       bg = ifelse(pass[drawn], FIGURE_BLUE, "#ffffff"))
    }
    graphics::text(log10(xlim[[1L]]) - 0.1 / 4.6 * diff(log10(xlim)), seq_len(K), factors$factor, adj = c(1, 0.5), cex = 0.75, col = FIGURE_INK)
    if (any(!pass)) {
      graphics::text(log10(xlim[[2L]]) + 0.08 / 4.6 * diff(log10(xlim)), which(!pass),
                     ifelse(empty[!pass], "empty", "did not pass"), adj = c(0, 0.5), cex = 0.68, col = FIGURE_INK_2)
    }
    label <- function(d) if (d >= -4 && d <= 6) format(10^d, big.mark = ",", scientific = FALSE, trim = TRUE, drop0trailing = TRUE) else sprintf("1e%+d", d)
    graphics::axis(1L, at = decades, labels = vapply(decades, label, ""), col = FIGURE_AXIS, col.ticks = FIGURE_AXIS,
                   cex.axis = 0.75, lwd = 0.8, mgp = c(2, 0.5, 0), tcl = -0.25)
    graphics::mtext("screen statistic, in multiples of the noise threshold (logarithmic)", side = 1L, line = 1.9, cex = 0.75, col = FIGURE_INK_2)
    figure_heading("Factors against the noise screen",
                   paste0("Run ", run, ": ", sum(pass), " of ", K, " fitted factor", if (K == 1L) "" else "s", " passed"))
  })
  c(list(name = "factor_screen", title = "Factors against the noise screen", caption = caption,
         tables = list("tables/factors.tsv")), made)
}

# Figure 3: the strongest traits of each factor ---------------------------------

figure_factor_traits <- function(dir, tables, run, top = 8L) {
  V <- tables$V[, tables$passing, drop = FALSE]
  K <- ncol(V)
  labels <- tables$factors$label[match(colnames(V), tables$factors$factor)]
  columns <- min(K, if (K <= 4L) K else if (K <= 16L) 3L else 4L)
  rows <- ceiling(K / columns)
  panel_w <- 3.4
  panel_h <- 0.55 + top * 0.17 + 0.3
  top_margin <- FIGURE_HEAD
  width <- max(columns * panel_w + 0.2, 5.2)
  height <- top_margin + rows * panel_h + 0.15
  label_in <- 1.55                                    # room for the trait names of a panel
  floor <- 0.05                                       # a trait below this share of the largest loading is not listed
  caption <- paste0(
    "One panel per factor that passed the noise screen, with the up to ", top, " traits that load on it most strongly; ",
    "a trait whose loading is below a twentieth of the largest one of the factor is not listed. ",
    "A bar is the loading of the trait on the scale the model was fitted on (the loading divided by the fit unit of the ",
    "trait); red bars point to positive and ",
    "blue bars to negative loadings. The sign of a factor as a whole is arbitrary: what carries meaning is which traits ",
    "share a sign and which oppose each other. Each panel has its own axis, given under it. The line under a factor's ",
    "name is its label: an enriched gene set where there is one, otherwise its top traits.")
  made <- draw_figure(dir, "factor_traits", width, height, function() {
    graphics::par(mfrow = c(rows, columns), omi = c(0.15, 0.1, top_margin, 0.1),
                  mai = c(0.3, label_in, 0.55, 0.25), xaxs = "i", yaxs = "i")
    graphics::par(cex = 1)                            # a layout of panels shrinks the text otherwise
    for (k in seq_len(K)) {
      loading <- V[, k]
      shown <- order(-abs(loading), seq_along(loading))
      shown <- utils::head(shown[abs(loading[shown]) > 0 & abs(loading[shown]) >= floor * max(abs(loading))], top)
      limit <- scale_limit(loading[shown])
      graphics::plot.new()
      graphics::plot.window(xlim = c(-limit, limit), ylim = c(top + 0.5, 0.5))
      graphics::segments(c(-limit, limit), 0.5, c(-limit, limit), top + 0.5, col = FIGURE_GRID, lwd = 0.8)
      at <- seq_along(shown)
      graphics::rect(pmin(0, loading[shown]), at - 0.3, pmax(0, loading[shown]), at + 0.3,
                     col = ifelse(loading[shown] > 0, FIGURE_RED, FIGURE_BLUE), border = NA)
      graphics::segments(0, 0.5, 0, top + 0.5, col = FIGURE_AXIS, lwd = 0.8)
      graphics::text(-limit - 0.04 * 2 * limit, at, short_label(tables$trait_name[names(loading)[shown]], 24L),
                     adj = c(1, 0.5), cex = 0.7, col = FIGURE_INK)
      graphics::text(c(-limit, 0, limit), top + 0.5 + 0.13 / 0.17, c(paste0("\u2212", format(limit)), "0", format(limit)),
                     adj = c(0.5, 0.5), cex = 0.62, col = FIGURE_INK_2)
      left_edge <- graphics::grconvertX(0.06, from = "nfc", to = "user")
      graphics::text(left_edge, 0.5 - 0.36 / 0.17, colnames(V)[[k]], adj = c(0, 0.5), cex = 0.85, font = 2L, col = FIGURE_INK)
      graphics::text(left_edge, 0.5 - 0.16 / 0.17, short_label(labels[[k]], 50L), adj = c(0, 0.5), cex = 0.62, col = FIGURE_INK_2)
    }
    figure_heading("The strongest traits of each factor",
                   paste0("Run ", run, ": the up to ", top, " traits with the largest loadings on each of ", K,
                          " factor", if (K == 1L) "" else "s"))
  })
  c(list(name = "factor_traits", title = "The strongest traits of each factor", caption = caption,
         tables = list("tables/loadings.tsv", "tables/traits.tsv", "tables/factors.tsv")), made)
}

# Figure 4: the most enriched gene sets of each factor --------------------------

# The gene sets the validation counted as enriched: for a factor with n
# enriched sets, its n rows of the enrichment table with the smallest q.
enriched_sets <- function(tables, per_factor = 3L) {
  rows <- list()
  for (factor in tables$passing) {
    n <- tables$factors$gene_sets_enriched[match(factor, tables$factors$factor)]
    if (is.na(n) || n < 1L) next
    own <- tables$enrichment[tables$enrichment$factor == factor, , drop = FALSE]
    own <- own[order(own$q, own$p, seq_len(nrow(own))), , drop = FALSE]
    rows[[length(rows) + 1L]] <- utils::head(own, min(n, per_factor))
  }
  if (length(rows)) do.call(rbind, rows) else NULL
}

figure_enrichment <- function(dir, tables, run) {
  sets <- enriched_sets(tables)
  if (is.null(sets)) return(NULL)
  n <- nrow(sets)
  strength <- -log10(pmax(sets$q, 1e-300))
  limit <- max(ceiling(max(strength)), 2)
  labels <- short_label(sets$gene_set, 58L)
  first <- !duplicated(sets$factor)
  group_gap <- 0.5
  y <- seq_len(n) + cumsum(first) * group_gap - group_gap
  row_h <- 0.24
  left <- max(nchar(labels)) * 0.075 + 0.95
  top <- FIGURE_HEAD + 0.25
  bottom <- 0.8
  plot_w <- 3.2
  width <- left + plot_w + 1.3
  height <- top + (max(y) + 0.5) * row_h + bottom
  with_sets <- length(unique(sets$factor))
  caption <- paste0(
    "Gene sets that the validation found enriched among the genes nearest to the top variants of a factor, for the ",
    with_sets, " factor", if (with_sets == 1L) "" else "s", " that have one; up to three per factor, the most significant first. ",
    "The bar is \u2212log10 of the q value (false discovery rate over all gene sets tested for the factor). The numbers at ",
    "the end of a bar are the genes of the factor that are in the set, out of the genes of the factor. ",
    "An enriched gene set is a statistical observation about the nearest genes, not a demonstrated mechanism.")
  made <- draw_figure(dir, "enrichment", width, height, function() {
    graphics::par(mai = c(bottom, left, top, width - left - plot_w), xaxs = "i", yaxs = "i")
    graphics::plot.new()
    graphics::plot.window(xlim = c(0, limit), ylim = c(max(y) + 0.5, 0.5))
    ticks <- pretty(c(0, limit), n = 5L)
    ticks <- ticks[ticks <= limit]
    graphics::segments(ticks, 0.5, ticks, max(y) + 0.5, col = FIGURE_GRID, lwd = 0.8)
    graphics::rect(0, y - 0.25, strength, y + 0.25, col = FIGURE_BLUE, border = NA)
    graphics::segments(0, 0.5, 0, max(y) + 0.5, col = FIGURE_AXIS, lwd = 0.8)
    unit <- limit / plot_w                             # axis units per inch
    graphics::text(-0.08 * unit, y, labels, adj = c(1, 0.5), cex = 0.74, col = FIGURE_INK)
    graphics::text(-(left - 0.12) * unit, y[first], sets$factor[first], adj = c(0, 0.5), cex = 0.8, font = 2L, col = FIGURE_INK)
    graphics::text(strength + 0.06 * unit, y, paste0(sets$overlap, " of ", sets$factor_genes), adj = c(0, 0.5), cex = 0.68, col = FIGURE_INK_2)
    graphics::axis(1L, at = ticks, col = FIGURE_AXIS, col.ticks = FIGURE_AXIS, cex.axis = 0.75, lwd = 0.8,
                   mgp = c(2, 0.5, 0), tcl = -0.25)
    graphics::mtext("\u2212log10 q", side = 1L, line = 1.9, cex = 0.75, col = FIGURE_INK_2)
    figure_heading("Enriched gene sets of the factors",
                   paste0("Run ", run, ": ", with_sets, " of ", length(tables$passing), " factor",
                          if (length(tables$passing) == 1L) "" else "s", " with an enriched gene set"))
  })
  c(list(name = "enrichment", title = "Enriched gene sets of the factors", caption = caption,
         tables = list("tables/enrichment.tsv", "tables/factors.tsv")), made)
}

# All figures of a report -------------------------------------------------------

# Raised when a figure, its caption or the front page changes, so that the
# figures of a report drawn by an older pipeline are drawn again.
FIGURES_VERSION <- 1L

# Draws the figures of the report bundle at `report` and writes its front
# page. Returns the list that is also written to figures/figures.json. A
# report without a factor that passed the screen gets the screen figure only.
draw_report_figures <- function(report) {
  dir <- file.path(report, "figures")
  ensure_dir(dir)
  unlink(list.files(dir, full.names = TRUE))
  manifest <- read_json(file.path(report, "manifest.json"))
  run <- manifest$run
  tables <- read_report_tables(report)
  figures <- list(figure_screen(dir, tables, run))
  not_drawn <- list()
  if (length(tables$passing)) {
    figures <- c(list(figure_loadings(dir, tables, run)), figures, list(figure_factor_traits(dir, tables, run)))
    enrichment <- figure_enrichment(dir, tables, run)
    if (is.null(enrichment)) {
      not_drawn$enrichment <- "No factor has a gene set enriched at the threshold of the run."
    } else figures <- c(figures, list(enrichment))
  } else {
    reason <- "No factor passed the noise screen, so there is no factor to show."
    not_drawn <- list(loadings = reason, factor_traits = reason, enrichment = reason)
  }
  index <- list(figures_version = FIGURES_VERSION, run = run, figures = figures,
                not_drawn = if (length(not_drawn)) not_drawn else structure(list(), names = character()))
  write_json(index, file.path(dir, "figures.json"))
  write_report_page(report, tables, manifest, index)
  index
}

# TRUE when the report at `report` has the figures and the front page of this
# version: the list of figures, every file it names, and index.html.
report_has_figures <- function(report) {
  file <- file.path(report, "figures", "figures.json")
  if (!file.exists(file) || !file.exists(file.path(report, "index.html"))) return(FALSE)
  index <- tryCatch(read_json(file), error = function(e) NULL)
  if (!identical(as.integer(index$figures_version), FIGURES_VERSION)) return(FALSE)
  files <- unlist(lapply(index$figures, function(figure) unlist(figure$files)))
  all(file.exists(file.path(report, "figures", files)))
}

# flare-run figures --report <report>: draw the figures of a report again.
usage_figures <- function() {
  say("Usage:")
  say("  flare-run figures --report <report>")
  say("  --report   report bundle of a finished run (the directory with manifest.json)")
  say("Draws the figures of the report into <report>/figures and writes <report>/index.html, from the")
  say("tables of the report. Nothing is fitted and no table is changed.")
  say("Exit codes: 0 drawn; 1 the arguments are wrong; 3 the figures could not be drawn.")
}

figures_command <- function(args) {
  parsed <- tryCatch(parse_arguments(args, "report"), error = function(e) e)
  if (inherits(parsed, "error") || length(parsed$positional) || is.null(parsed$options$report)) {
    if (inherits(parsed, "error")) say(conditionMessage(parsed))
    usage_figures()
    return(EXIT_SPEC)
  }
  report <- parsed$options$report
  if (!file.exists(file.path(report, "manifest.json"))) {
    say("--report: there is no report bundle at ", report, " (no manifest.json).")
    return(EXIT_SPEC)
  }
  index <- tryCatch(draw_report_figures(report), error = function(e) e)
  if (inherits(index, "error")) {
    say("The figures could not be drawn: ", conditionMessage(index))
    return(EXIT_FAILED)
  }
  for (figure in index$figures) say("  figures/", figure$files$png, "  ", figure$title)
  for (name in names(index$not_drawn)) say("  not drawn: ", name, " (", index$not_drawn[[name]], ")")
  say("Front page: ", file.path(report, "index.html"))
  EXIT_OK
}

# The front page of a report bundle -----------------------------------------------
#
# One static HTML file next to the manifest, for a reader who opens the
# report folder and wants to see what the run found before reading tables.
# It shows the counts of the run, the figures with their captions, the table
# of the factors that passed the screen, and where every file of the bundle
# is. It needs no network and no program besides a browser: the figures are
# the PNG files of figures/, linked by relative paths, and there is no
# script on the page.
#
# Names of traits, gene sets and runs come from the user's files, so every
# piece of text is escaped before it is written into the page. Like the
# tables, the page carries no time and no path of this machine.

html_escape <- function(text) {
  text <- as.character(text)
  text[is.na(text)] <- ""
  for (pair in list(c("&", "&amp;"), c("<", "&lt;"), c(">", "&gt;"), c("\"", "&quot;"), c("'", "&#39;"))) {
    text <- gsub(pair[[1L]], pair[[2L]], text, fixed = TRUE)
  }
  text
}

REPORT_PAGE_STYLE <- paste(
  ":root { color-scheme: light; }",
  "body { margin: 0; background: #f9f9f9; color: #191919; font: 16px/1.5 system-ui, -apple-system, 'Segoe UI', sans-serif; }",
  "main { max-width: 1080px; margin: 0 auto; padding: 24px 16px 56px; }",
  "h1 { font-size: 1.6rem; margin: 0 0 4px; }",
  "h2 { font-size: 1.2rem; margin: 40px 0 8px; }",
  "p { margin: 8px 0; max-width: 46rem; }",
  ".sub { color: #666666; }",
  ".verdict { background: #ffffff; border: 1px solid #e7e7e7; border-left: 4px solid #257de0; border-radius: 6px; padding: 12px 16px; margin: 16px 0; max-width: 46rem; }",
  ".verdict.none { border-left-color: #9c9c9c; }",
  ".tiles { display: flex; flex-wrap: wrap; gap: 12px; margin: 16px 0; }",
  ".tile { background: #ffffff; border: 1px solid #e7e7e7; border-radius: 6px; padding: 10px 16px; min-width: 132px; }",
  ".tile .value { font-size: 1.5rem; font-weight: 600; }",
  ".tile .label { color: #666666; font-size: 0.85rem; }",
  "figure { background: #ffffff; border: 1px solid #e7e7e7; border-radius: 6px; margin: 16px 0; padding: 12px; }",
  "figure .plot { overflow-x: auto; }",
  "figure img { display: block; max-width: 100%; height: auto; }",
  "figcaption { color: #444444; font-size: 0.9rem; margin-top: 10px; max-width: 52rem; }",
  "figcaption .files { color: #666666; display: block; margin-top: 6px; }",
  ".scroll { overflow-x: auto; background: #ffffff; border: 1px solid #e7e7e7; border-radius: 6px; }",
  "table { border-collapse: collapse; width: 100%; font-size: 0.9rem; }",
  "th, td { text-align: left; padding: 6px 10px; border-bottom: 1px solid #e7e7e7; vertical-align: top; }",
  "th { color: #666666; font-weight: 600; white-space: nowrap; }",
  "td.number { text-align: right; font-variant-numeric: tabular-nums; }",
  "code { font: 0.88em ui-monospace, SFMono-Regular, Menlo, monospace; background: #efefef; border-radius: 3px; padding: 1px 4px; }",
  "a { color: #1757ac; }",
  "ul { padding-left: 20px; max-width: 46rem; }",
  sep = "\n")

REPORT_FILES <- list(
  c("tables/factors.tsv", "one row per fitted factor: the noise screen, the label and what the label rests on"),
  c("tables/loadings.tsv", "traits x factors, the loadings in the units of each trait"),
  c("tables/scores.tsv.gz", "variants x factors, the scores"),
  c("tables/traits.tsv", "the traits: sample size, heritability, whether selected and why, the unit of the fit"),
  c("tables/trait_pairs.tsv", "genetic correlation and LD score regression intercept of every pair of traits"),
  c("tables/variants.tsv", "the variants of the panel with position, nearest gene and number of graph neighbours"),
  c("tables/top_loci.tsv", "the variants with the largest scores of each factor"),
  c("tables/enrichment.tsv", "gene sets tested for each factor, with P and q"),
  c("tables/convergence.tsv", "the convergence record of the fit"),
  c("tables/graph_check.json", "the variant graph and its coverage of the panel"),
  c("tables/neighbours.tsv.gz", "the neighbours of every variant in the graph"),
  c("figures/figures.json", "the figures of this page with their captions and the tables they are drawn from"),
  c("manifest.json", "checksums of the inputs and of every table, and the versions of the software"),
  c("run_spec.yaml", "the run specification with every default and every answer filled in"),
  c("fit/fit.rds", "the fitted object, for users of R"))

write_report_page <- function(report, tables, manifest, index) {
  e <- html_escape
  count <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  factors <- tables$factors
  passing <- factors[factors$pass_screen %in% TRUE, , drop = FALSE]
  K <- nrow(factors)
  in_fit <- sum(!is.na(tables$traits$fit_unit))
  graph <- read_json(file.path(report, "tables", "graph_check.json"))
  convergence <- read_tsv(file.path(report, "tables", "convergence.tsv"))
  converged <- nrow(convergence) > 0L && all(convergence$converged %in% TRUE)
  enriched <- sum(passing$gene_sets_enriched > 0, na.rm = TRUE)

  tile <- function(value, label) paste0("<div class=\"tile\"><div class=\"value\">", e(value), "</div><div class=\"label\">", e(label), "</div></div>")
  tiles <- c(tile(count(in_fit), "traits in the fit"),
             if (!is.null(graph$variants)) tile(count(graph$variants), "variants in the panel"),
             tile(count(K), "factors fitted"),
             tile(count(nrow(passing)), "passed the noise screen"),
             tile(count(enriched), "with an enriched gene set"))
  verdict <- if (!converged) {
    "<div class=\"verdict none\">The convergence record of this fit does not show a converged fit. Do not read factors from this report; see <code>tables/convergence.tsv</code>.</div>"
  } else if (!nrow(passing)) {
    paste0("<div class=\"verdict none\">The fit converged, and ",
           if (K == 1L) "its one factor did not pass" else paste0("none of its ", count(K), " factors passed"),
           " the noise screen. This run found no factor to interpret.</div>")
  } else {
    paste0("<div class=\"verdict\">The fit converged. ", count(nrow(passing)), " of ", count(K), " fitted factor", if (K == 1L) "" else "s",
           " passed the noise screen, and ", count(enriched), " of them ", if (enriched == 1L) "has" else "have",
           " at least one enriched gene set. Factors that did not pass are not shown below and are not to be read as factors.</div>")
  }

  figure <- function(f) {
    links <- c(paste0("<a href=\"figures/", e(f$files$png), "\">PNG</a>"), paste0("<a href=\"figures/", e(f$files$pdf), "\">PDF</a>"),
               vapply(unlist(f$tables), function(t) paste0("<a href=\"", e(t), "\"><code>", e(t), "</code></a>"), ""))
    paste0("<figure id=\"", e(f$name), "\">\n<div class=\"plot\"><img src=\"figures/", e(f$files$png), "\" alt=\"", e(f$title), "\" width=\"",
           round(f$width_in * 100), "\"></div>\n<figcaption><strong>", e(f$title), ".</strong> ", e(f$caption),
           "<span class=\"files\">Files: ", paste(links, collapse = " \u00b7 "), "</span></figcaption>\n</figure>")
  }
  not_drawn <- if (length(index$not_drawn)) {
    paste0("<p class=\"sub\">Not drawn: ", paste(vapply(names(index$not_drawn), function(name) {
      paste0("<code>", e(name), "</code> (", e(index$not_drawn[[name]]), ")")
    }, ""), collapse = "; "), "</p>")
  }

  factor_rows <- if (nrow(passing)) vapply(seq_len(nrow(passing)), function(i) {
    f <- passing[i, ]
    paste0("<tr><td><strong>", e(f$factor), "</strong></td><td>", e(f$label), "</td><td>", e(f$label_basis),
           "</td><td class=\"number\">", count(f$n_traits), "</td><td class=\"number\">", count(f$n_variants),
           "</td><td>", e(f$top_traits), "</td></tr>")
  }, "") else character()
  factor_table <- if (nrow(passing)) c(
    "<h2>Factors that passed the noise screen</h2>",
    "<p class=\"sub\">The label of a factor is a gene set that is enriched among the genes nearest to its top variants, where there is one, and otherwise its top traits. The column next to it says which, with the numbers. All columns are those of <code>tables/factors.tsv</code>.</p>",
    "<div class=\"scroll\"><table>",
    "<thead><tr><th>Factor</th><th>Label</th><th>What the label rests on</th><th>Traits</th><th>Variants</th><th>Top traits</th></tr></thead>",
    "<tbody>", factor_rows, "</tbody></table></div>")

  present <- Filter(function(entry) file.exists(file.path(report, entry[[1L]])), REPORT_FILES)
  files <- vapply(present, function(entry) {
    paste0("<li><a href=\"", e(entry[[1L]]), "\"><code>", e(entry[[1L]]), "</code></a>: ", e(entry[[2L]]), "</li>")
  }, "")
  software <- manifest$software
  lines <- c(
    "<!doctype html>", "<html lang=\"en\">", "<head>", "<meta charset=\"utf-8\">",
    "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">",
    paste0("<title>FLARE report: ", e(manifest$run), "</title>"),
    "<style>", REPORT_PAGE_STYLE, "</style>", "</head>", "<body>", "<main>",
    paste0("<h1>FLARE report: run ", e(manifest$run), "</h1>"),
    paste0("<p class=\"sub\">FLARE ", e(software$FLARE), ", pipeline ", e(software$pipeline), ", R ", e(software$R),
           ". This page is drawn from the tables of this folder and can be opened without a network.</p>"),
    verdict, "<div class=\"tiles\">", tiles, "</div>",
    "<h2>Figures</h2>", vapply(index$figures, figure, ""), not_drawn,
    factor_table,
    "<h2>How to read this report</h2>", "<ul>",
    "<li>A factor is a pattern of effects that a set of variants has on several traits at once. Its loadings say which traits take part, its scores which variants.</li>",
    "<li>The sign of a factor as a whole is arbitrary. What carries meaning is which traits share a sign on a factor and which oppose each other.</li>",
    "<li>A loading of exactly zero means the trait is not on the factor. FLARE sets small loadings to zero; that is part of the method.</li>",
    "<li>An enriched gene set is a statistical observation about the genes nearest to the top variants of a factor. It is a lead to follow up, not a demonstrated mechanism. A factor without one is named by its top traits and has no biological name.</li>",
    "</ul>",
    "<h2>Files of this report</h2>", "<ul>", files, "</ul>",
    "</main>", "</body>", "</html>")
  con <- file(file.path(report, "index.html"), open = "wb")
  on.exit(close(con))
  writeLines(enc2utf8(lines), con, sep = "\n", useBytes = TRUE)
  invisible(file.path(report, "index.html"))
}
