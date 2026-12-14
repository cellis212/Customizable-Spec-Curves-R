# Two introductory displays. All numbers, points, intervals and marks
# come from the validated runs passed in by make_figures.R.
#
# The input order must not determine the figure. Assign illustration
# column numbers in specification-ID order before sorting by estimate.
reading_panel <- function(x, dimensions, expected) {
  stopifnot(nrow(x) == expected, all(x$status == "ok"),
            sum(x$preferred) == 1L, !anyDuplicated(x$spec_id),
            !anyDuplicated(x[names(dimensions)]),
            all(is.finite(x$estimate)), all(is.finite(x$ci_lower)),
            all(is.finite(x$ci_upper)), all(x$ci_lower <= x$estimate),
            all(x$estimate <= x$ci_upper))
  x <- x[order(x$spec_id), , drop = FALSE]
  x$column <- seq_len(nrow(x))
  x <- x[order(x$estimate, x$spec_id), , drop = FALSE]
  marks <- lapply(names(dimensions), function(key) {
    pos <- match(x[[key]], names(dimensions[[key]]))
    if (anyNA(pos)) stop("Unknown option in ", key)
    pos
  })
  list(rows = x, labels = dimensions, marks = marks)
}

# Use a common point scale for the table, plot and aligned rows. Setting
# the coordinates explicitly keeps the labels readable at journal width.
reading_figure <- function(results, example) {
  portfolios <- match.arg(example, c("portfolios", "banks")) == "portfolios"
  if (portfolios) {
    panel <- reading_panel(subset(results, period == "original"), list(
      breakpoints = c(quintile = "Quintiles", decile = "Deciles"),
      weighting = c(ew = "Equal", vw = "Value"),
      rebalancing = c(annual = "Annual", semiannual = "Semiannual",
                      quarterly = "Quarterly", monthly = "Monthly"),
      screen = c(none = "None", me_nyse20 = "Size", price5 = "Price", nyse_only = "NYSE")
    ), 10L)
    stopifnot(length(unique(panel$rows$n_obs)) == 1L)
    groups <- c("Groups", "Weights", "Rebalance", "Screen")
    levels_y <- list(c(243, 253), c(267, 277), c(291, 301, 311, 321), c(335, 345, 355, 365))
    height <- 377
    left <- 115
    bottom <- 214
    top <- 131
    ticks <- (0:4) / 5
    scale_y <- function(v) bottom - 100 * v
  } else {
    panel <- reading_panel(subset(results, outcome_measure == "log_gini" & time_effects == "year"),
      list(controls = c(none = "None", bll = "BLL", bll_no_unemp = "Excl. unemployment"),
           states = c(all = "All", drop_hi_ut_va = "Omit HI, UT, VA",
                      drop_pre1976 = "Omit early adopters"),
           window = c(y2006 = "1976-2006", y1999 = "1976-1999"),
           timing = c(after = "Year after", from = "Reform year")), 36L)
    groups <- c("Controls", "States", "Period", "Treatment")
    levels_y <- list(c(211, 221, 231), c(247, 257, 267), c(283, 293), c(309, 319))
    height <- 334
    left <- 124
    bottom <- 184
    top <- 20
    ticks <- (-4:1) / 100
    scale_y <- function(v) 56 - 3200 * v
  }

  width <- 468
  ink <- "#18394C"
  rust <- "#A03D0A"
  ci <- "#527388"
  rule <- "#CFDADB"
  gold <- "#FFF0D8"
  grobs <- list()
  add <- function(g) grobs[[length(grobs) + 1L]] <<- g
  label <- function(x, y, text, align = "centre", size = 9, bold = FALSE, col = ink) {
    add(grid::textGrob(text, x / width, 1 - y / height, just = c(align, "centre"),
      gp = grid::gpar(fontfamily = "serif", fontsize = size,
                      fontface = if (bold) "bold" else "plain", col = col)))
  }
  rect <- function(x, y, w, h, col) {
    add(grid::rectGrob(x / width, 1 - y / height, w / width, h / height,
                       gp = grid::gpar(col = NA, fill = col)))
  }
  segment <- function(x1, y1, x2, y2, col = rule, lwd = 0.55, lty = 1) {
    add(grid::segmentsGrob(x1 / width, 1 - y1 / height, x2 / width, 1 - y2 / height,
                           gp = grid::gpar(col = col, lwd = lwd, lty = lty)))
  }
  diamond <- function(x, y) {
    add(grid::polygonGrob((x + c(0, 4, 0, -4)) / width, 1 - (y + c(-4, 0, 4, 0)) / height,
                          gp = grid::gpar(col = NA, fill = rust)))
  }
  r <- panel$rows
  ref <- r$preferred
  n <- nrow(r)
  dx <- (466 - left) / n
  x <- left + (seq_len(n) - 0.5) * dx
  y <- scale_y(r$estimate)
  low <- scale_y(r$ci_lower)
  high <- scale_y(r$ci_upper)
  if (any(y < top | y > bottom) || (!portfolios && any(high < top | low > bottom)))
    stop("Update the figure scale before plotting this range.")
  col <- ifelse(ref, rust, ink)
  rect(x[ref], (top + height - 5) / 2, dx * 0.95, height - 5 - top, gold)
  if (portfolios) {
    t <- r[order(r$column), ]
    tx <- 80.4 + 36.9 * t$column
    label(1, 7, "A    A robustness table", "left", 11, TRUE)
    label(466, 7, paste("1963-1990     ", t$n_obs[1], "months"), "right")
    rect(tx[t$preferred], 60, 36, 83, gold)
    segment(0, c(18, 102), width, c(18, 102), ink, 0.8)
    segment(0, c(33, 49), width, c(33, 49))
    label(1, c(26, 42, 56, 68, 80, 92),
          c("Column", "Return (%)", "Stock groups", "Weights", "Months between sorts",
            "Extra screen"), "left")
    label(tx, 26, sprintf("(%d)", t$column))
    label(tx, 42, sprintf("%.2f", t$estimate), size = 10, bold = TRUE)
    label(tx, 56, c(quintile = 5, decile = 10)[t$breakpoints])
    label(tx, 68, panel$labels$weighting[t$weighting])
    label(tx, 80, c(annual = 12, semiannual = 6, quarterly = 3, monthly = 1)[t$rebalancing])
    label(tx, 92, panel$labels$screen[t$screen])
    label(1, 119, "B    The same columns ordered by return", "left", 11, TRUE)
    label(1, 160, "Mean monthly\nreturn (%)", "left")
    label(1, 224, "Table column", "left", bold = TRUE)
    label(x, 224, sprintf("(%d)", r$column), col = col)
  } else {
    label(1, 7, "Deregulation coefficient, log Gini", "left", 11, TRUE)
    label(465, 7, "Pointwise 95% intervals", "right")
    diamond(5, 119)
    label(14, 124, sprintf("BLL benchmark\n%.4f", r$estimate[ref]), "left", bold = TRUE, col = rust)
    label(1, 194, "Position on the curve", "left", bold = TRUE)
    at <- c(1, seq(5, 30, 5), n)
    label(x[at], 194, at)
  }
  segment(left, scale_y(ticks), 466, scale_y(ticks))
  segment(left, scale_y(0), 466, scale_y(0), ink, 0.8)
  label(left - 6, scale_y(ticks), if (portfolios) sprintf("%.1f", ticks) else
        ifelse(ticks == 0, "0", sprintf("%.3f", ticks)), "right")
  if (portfolios) {
    segment(x[ref], y[ref], x[ref], bottom, rust, lty = 2)
    label(x[ref] - 55, 140, sprintf("Benchmark (%d)    %.2f%%", r$column[ref],
          r$estimate[ref]), "right", bold = TRUE, col = rust)
    segment(x[ref] - 50, 140, x[ref] - 6, y[ref] - 3, rust)
  } else {
    colour <- ifelse(ref, rust, ci)
    segment(x, low, x, high, colour, 0.85)
    segment(x - 1.9, low, x + 1.9, low, colour, 0.85)
    segment(x - 1.9, high, x + 1.9, high, colour, 0.85)
  }
  add(grid::circleGrob(x[!ref] / width, 1 - y[!ref] / height,
       r = grid::unit(if (portfolios) 2.65 else 2.3, "pt"), gp = grid::gpar(fill = ink, col = NA)))
  diamond(x[ref], y[ref])
  for (i in seq_along(groups)) {
    yy <- levels_y[[i]]
    segment(0, yy[1] - 7, width, yy[1] - 7)
    label(1, yy[1], groups[i], "left", bold = TRUE)
    label(left - 6, yy, unname(panel$labels[[i]]), "right")
    rect(x, yy[panel$marks[[i]]], if (portfolios) 7.2 else 5.3, 3.7, col)
  }
  segment(0, height - 5, width, height - 5)
  list(plot = do.call(grid::grobTree, grobs), width = width / 72, height = height / 72)
}
