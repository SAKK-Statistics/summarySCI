#' Stacked barplot over time
#'
#' Generates stacked barplots of a categorical variable over time for one or
#' multiple sub-groups. Each bar shows the distribution of the levels of `var`
#' at one time point in one group, optionally with the percentages printed
#' inside the segments and a table of patient numbers beneath the horizontal
#' axis.
#'
#' Two layouts of the data are supported:
#' * `var` names **one** categorical column (long format): its levels are
#'   stacked, and percentages are relative to the number of non-missing
#'   observations in the bar (or all observations if `missing = TRUE`).
#' * `var` names **several** columns coded `"Yes"` / `"No"` (wide format, e.g.
#'   one column per adverse event): each column becomes one segment holding the
#'   number of `"Yes"` answers, and percentages are relative to the number of
#'   patients in the bar (`id`, or rows if `id` is `NULL`). Missing values
#'   count as `"No"`. Since a patient may answer `"Yes"` to several columns,
#'   the segments can add up to more than 100%.
#'
#' @param data A data frame or tibble containing the data to be plotted.
#' @param var Name of the column(s) in `data` to be stacked. A single column
#' supports bare or quoted names; several columns are given as a character
#' vector.
#' @param order Name of the column in `data` containing the time points of
#' interest. Numeric time points are sorted numerically; factors keep their
#' level order; character values are sorted by the number they contain (e.g.
#' `"Visit 2"` before `"Visit 10"`), or by order of appearance if they contain
#' none. If left empty, a single time point is assumed and one bar is drawn per
#' group. Rows with a missing time point are dropped.
#' @param visit Name of the column in `data` containing descriptive labels
#' for the time points (the first label observed at each time point is used).
#' Optional.
#' @param group Name of the column in `data` containing the grouping variable
#' (e.g., treatment arms). If left empty, a single group is assumed. Rows with
#' a missing group are dropped.
#' @param id Name of the column in `data` identifying the patient. Only used
#' when `var` names several Yes/No columns, as the denominator of the
#' percentages. Default is `NULL`, which counts rows instead.
#' @param group_names A character vector containing the names of the groups
#' to be displayed on the x-axis. The order must match `levels(factor(data$group))`.
#' Default is `NULL`, which falls back to the group names found in the data.
#' @param group_names_short A character vector containing short names or
#' abbreviations for the groups, displayed beneath the bars and in the table of
#' patient numbers. Optional. Defaults to `group_names`.
#' @param level_names A character vector containing the names of the stacked
#' segments to be displayed in the legend. The order must match the levels of
#' `var` (or the columns in `var`). Default is `NULL`, which uses the levels
#' (or column names) themselves.
#' @param scale The quantity on the y-axis. Either `"percent"` (the default) or
#' `"count"`.
#' @param missing A logical toggle switch adding missing values of `var` as a
#' segment of their own, on top of the stack, hatched in grey on white rather
#' than coloured. Default is `FALSE`, which drops them. Only used when `var` is
#' a single column.
#' @param missing_text Legend text for the missing-value segment. Default is
#' `"Missing"`.
#' @param main Title of the plot. Defaults to `""` (no title).
#' @param xlab A label for the x-axis. Default is `NULL`, which uses `"Time"`
#' if there are several time points, otherwise `"Group"`.
#' @param ylab A label for the y-axis. Default is `NULL`, which uses
#' `"Percentage of patients"` or `"Number of patients"` depending on `scale`.
#' @param ylim The y-axis limits of the plot as a numeric vector of length 2.
#' Default is `NULL`, which spans `0` to `100` for percentages (more if the
#' stacks exceed 100%) and `0` to the tallest stack for counts.
#' @param y_ticks A numeric vector specifying the explicit tick positions on the
#' y-axis. Default is `NULL`, which falls back to automatic tick placement.
#' @param col A character vector of hex colors or color names to use for the
#' stacked segments, bottom to top. Recycled if shorter than the number of
#' segments. The missing-value segment (see `missing`) is always hatched and
#' takes no color. Default is `NULL`, which applies the SCI color palette
#' without its lightest shade.
#' @param greyscale A logical toggle switch replacing the color palette by a
#' sequential grey ramp, for print or black-and-white reproduction. Default is
#' `FALSE`. Ignored if `col` is supplied.
#' @param percent_labels A logical toggle switch enabling the percentage labels
#' printed inside the segments. Default is `TRUE`. Empty segments, and segments
#' too thin to hold a label, are left unlabelled.
#' @param col_percent A character value giving the color of the percentage
#' labels. Default is `NULL`, which picks black or white per segment, whichever
#' contrasts better with the fill.
#' @param cex_percent A numeric value specifying the font size of the percentage
#' labels. Default is `NULL`, which sizes them to fit the width of the bars
#' (at most `0.8`). A number is used as given, even if labels then overflow
#' narrow bars.
#' @param digits A numeric value indicating the number of decimal places shown
#' in the percentage labels. Default is `0`.
#' @param bar_width A numeric value giving the width of each bar in x-axis
#' units. Default is `NULL`, which fills about 70% of each time point with the
#' cluster of group bars.
#' @param cex_lab A numeric value specifying the font size of the main axis labels. Default is `1`.
#' @param cex_axis A numeric value specifying the font size of the axis tick marks. Default is `1`.
#' @param cex_n_patients A numeric value specifying the font size of the table
#' of patient numbers. Default is `0.7`.
#' @param cex_groups A numeric value specifying the font size of the group
#' labels beneath the bars (several groups over time). Default is `NULL`, which
#' uses `cex_n_patients` and shrinks the labels until they fit the bars. A
#' number is used as given, even if long labels then overlap.
#' @param risk_table A logical toggle switch enabling the table of patient
#' numbers (the denominator of each bar) beneath the x-axis. Default is `FALSE`.
#' @param missing_nr A numeric or character value indicating how zero-count patient
#' sizes on the x-axis should be displayed. Default is `0`. Can also be set to
#' `NA`, which leaves the cell blank.
#' @param rotate_labels A logical toggle switch rotating the x-axis tick labels
#' by 90 degrees. Default is `FALSE`.
#' @param mar_custom A numeric vector indicating the plot margins to be used in
#' the form `c(bottom, left, top, right)`. Default is `NULL`, which dynamically
#' calculates spacing for the labels, the table of patient numbers and the legend.
#' @param xlab_line A numeric value indicating the margin line offset for the x-axis label.
#' Default is `NULL`, which calculates an adaptive offset.
#' @param ylab_line A numeric value indicating the margin line offset for the y-axis label.
#' Default is `3.0`.
#' @param risk_table_name_pos Where the left-aligned group labels of the risk
#' table start, in margin lines left of the plot region (like `ylab_line`),
#' e.g. `4`. Default is `NULL`, which places them so that the longest label
#' ends just left of the plot region; the left margin is widened to fit them.
#' @param legend_position Position of the legend box. `"top"` (the default)
#' places it in one row above the bars, which keeps their full width;
#' `"right"` places it outside the plot region to the right of the bars;
#' `"none"` or `NULL` suppresses it. Other base R keywords (e.g.,
#' `"topright"`) place it inside the plot region, and a numeric pair `c(x, y)`
#' gives explicit coordinates. The margins are sized to the legend text.
#' @param legend_title Title of the legend box. Default is `NULL` (no title).
#' @param legend_offset A numeric vector of length 2 specifying an `inset` to
#' nudge a keyword-placed legend. Default is `c(0, 0)`.
#' @param legend_cex A numeric value specifying the font and element scaling size
#' inside the legend box. Default is `1`.
#' @param legend_bty The type of box border to be drawn around the legend.
#' Allowed values are `"n"` (no border, the default) and `"o"` (standard box frame).
#' @param stat_footnote Show what the bars display as a footnote in the
#' bottom-right corner, beneath the x-axis title: `TRUE` for the default text
#' (e.g. `"\% of patients with a non-missing value"`), a character string for a
#' text of your own, or `FALSE` (the default) for none.
#' @param ... Further graphical parameters passed on to `plot()`.
#'
#' @return Invisibly, a list with `counts` and `percent`, arrays indexed by
#' segment, group and time point, and `n`, the group-by-time matrix of
#' denominators.
#'
#' @examples
#' library(summarySCI)
#' data("hemoglobin_data")
#' hemoglobin_data$hb_cat <- cut(hemoglobin_data$hb, c(-Inf, 120, 140, Inf),
#'                               labels = c("< 120", "120-140", "> 140"))
#' stackedbarplotSCI(data = hemoglobin_data,
#'                   var = hb_cat,
#'                   order = visit_nr,
#'                   visit = visit,
#'                   group = Arm,
#'                   group_names_short = c("A", "B"),
#'                   legend_title = "Hemoglobin",
#'                   risk_table = TRUE)
#'
#' # Several Yes/No columns, one bar per arm
#' set.seed(14)
#' ae <- data.frame(id = 1:50,
#'                  arm = sample(c("Arm A", "Arm B"), 50, replace = TRUE),
#'                  fatigue = sample(c("Yes", "No"), 50, replace = TRUE),
#'                  nausea  = sample(c("Yes", "No"), 50, replace = TRUE))
#' stackedbarplotSCI(ae, var = c("fatigue", "nausea"), group = arm, id = id,
#'                   scale = "count", legend_title = "Adverse events")
#'
#' @export
stackedbarplotSCI <- function(data, var, order = NULL, visit = NULL,
                              group = NULL, id = NULL,
                              group_names = NULL, group_names_short = NULL,
                              level_names = NULL,
                              scale = c("percent", "count"),
                              missing = FALSE, missing_text = "Missing",
                              main = "", xlab = NULL, ylab = NULL,
                              ylim = NULL, y_ticks = NULL,
                              col = NULL, greyscale = FALSE,
                              percent_labels = TRUE, col_percent = NULL,
                              cex_percent = NULL, digits = 0, bar_width = NULL,
                              cex_lab = 1, cex_axis = 1, cex_n_patients = 0.7,
                              cex_groups = NULL,
                              risk_table = FALSE, missing_nr = 0,
                              rotate_labels = FALSE,
                              mar_custom = NULL, xlab_line = NULL,
                              ylab_line = 3.0, risk_table_name_pos = NULL,
                              legend_position = "top", legend_title = NULL,
                              legend_offset = c(0, 0), legend_cex = 1,
                              legend_bty = "n", stat_footnote = FALSE, ...) {

  if (missing(data)) stop("'data' must be specified.")
  data <- as.data.frame(data)
  scale <- match.arg(scale)

  # Accept quoted ("x", c("x", "y")) and unquoted (x) column names
  var_name   <- col_names(substitute(var),   function() var)
  order_name <- col_names(substitute(order), function() order)
  visit_name <- col_names(substitute(visit), function() visit)
  group_name <- col_names(substitute(group), function() group)
  id_name    <- col_names(substitute(id),    function() id)

  missing_cols <- setdiff(c(var_name, order_name, visit_name, group_name, id_name),
                          names(data))
  if (length(missing_cols) > 0)
    stop("Column(s) not found in 'data': ", paste(missing_cols, collapse = ", "), ".")

  keep <- rep(TRUE, nrow(data))
  if (!is.null(order_name)) keep <- keep & !is.na(data[[order_name]])
  if (!is.null(group_name)) keep <- keep & !is.na(data[[group_name]])
  data <- data[keep, , drop = FALSE]

  # --- Time points and groups as factors -------------------------------------
  # base::order(), since the argument 'order' masks the function here
  as_time_factor <- function(x) {
    if (is.factor(x)) return(droplevels(x))
    if (is.numeric(x)) return(factor(x, levels = sort(unique(x))))
    # text time points in natural order, as in summaryByVisit():
    # "Visit 2" before "Visit 10", "Cycle 1 Day 15" before "Cycle 2 Day 1"
    factor(as.character(x), levels = natural_levels(x))
  }
  tt <- if (is.null(order_name)) factor(rep("1", nrow(data))) else
    as_time_factor(data[[order_name]])
  # groups in natural order ("Arm 2" before "Arm 10"), as in the tables;
  # factor levels are kept
  gg <- if (is.null(group_name)) factor(rep("All", nrow(data))) else
    if (is.factor(data[[group_name]])) factor(data[[group_name]]) else
      as_natural_factor(as.character(data[[group_name]]))

  t_labels <- levels(tt)
  if (!is.null(visit_name)) {
    t_labels <- as.character(tapply(as.character(data[[visit_name]]), tt,
                                    function(z) z[1L]))
  }

  # --- Counts per segment, group and time point ------------------------------
  if (length(var_name) == 1L) {
    x   <- data[[var_name]]
    # categories in natural order (1, 2, ..., 10; "< 10%", "20%", ">90%"),
    # as in summaryTable(); factor levels are kept
    lev <- if (is.factor(x)) levels(x) else natural_levels(x)
    x   <- factor(as.character(x), levels = lev)
    missing_seg <- NULL
    if (isTRUE(missing) && anyNA(x)) {
      lev <- c(lev, missing_text)
      x   <- factor(ifelse(is.na(x), missing_text, as.character(x)), levels = lev)
      missing_seg <- length(lev)
    }
    counts <- unclass(table(x, gg, tt))
    n      <- apply(counts, c(2, 3), sum)
  } else {
    observed <- unique(unlist(lapply(data[var_name],
                                     function(z) as.character(unique(z)))))
    observed <- observed[!is.na(observed)]
    if (!all(observed %in% c("Yes", "No")))
      stop("When 'var' names several columns, all of them must be coded ",
           "'Yes' / 'No'. Found: ",
           paste(setdiff(observed, c("Yes", "No")), collapse = ", "), ".")

    counts <- array(0, dim = c(length(var_name), nlevels(gg), nlevels(tt)),
                    dimnames = list(var_name, levels(gg), levels(tt)))
    for (v in var_name) {
      yes <- !is.na(data[[v]]) & data[[v]] == "Yes"
      counts[v, , ] <- table(gg[yes], tt[yes])
    }
    n <- if (is.null(id_name)) unclass(table(gg, tt)) else
      tapply(data[[id_name]], list(gg, tt), function(z) length(unique(z)))
    n[is.na(n)] <- 0
    missing_seg <- NULL
  }
  names(dimnames(counts)) <- NULL
  n <- matrix(n, nrow = nlevels(gg), dimnames = list(levels(gg), levels(tt)))

  if (!is.null(level_names)) {
    if (length(level_names) != dim(counts)[1])
      stop("'level_names' must have one entry per segment (", dim(counts)[1], ").")
    dimnames(counts)[[1]] <- level_names
  }

  stackedbar_draw(counts, n, visit = t_labels,
                  group_names = group_names, group_names_short = group_names_short,
                  scale = scale, main = main, xlab = xlab, ylab = ylab,
                  ylim = ylim, y_ticks = y_ticks, col = col, greyscale = greyscale,
                  percent_labels = percent_labels, col_percent = col_percent,
                  cex_percent = cex_percent, digits = digits, bar_width = bar_width,
                  cex_lab = cex_lab, cex_axis = cex_axis,
                  cex_n_patients = cex_n_patients, cex_groups = cex_groups,
                  missing_seg = missing_seg, risk_table = risk_table,
                  missing_nr = missing_nr, rotate_labels = rotate_labels,
                  mar_custom = mar_custom, xlab_line = xlab_line,
                  ylab_line = ylab_line, risk_table_name_pos = risk_table_name_pos,
                  legend_position = legend_position, legend_title = legend_title,
                  legend_offset = legend_offset, legend_cex = legend_cex,
                  legend_bty = legend_bty,
                  stat_footnote = footnote_text(
                    stat_footnote,
                    bar_note(scale, missing_shown = !is.null(missing_seg),
                             yes_no = length(var_name) > 1L)),
                  ...)
}

#' Draw a stacked barplot from pre-computed counts
#'
#' Drawing back end shared by [stackedbarplotSCI()], which counts raw data, and
#' [plotByVisit()], which reads the counts off a [summaryByVisit()] table.
#' @inheritParams stackedbarplotSCI
#'
#' @param counts Numeric array of counts indexed by segment, group and time
#' point, with dimnames.
#' @param n Numeric group-by-time matrix of denominators for the percentages.
#' @param visit Character vector of labels for the time points, one per
#' column of the third dimension of `counts`.
#' @param missing_seg Index of the segment holding the missing values, drawn
#' hatched instead of coloured. Default is `NULL` (none).
#' @param stat_footnote The text of the footnote in the bottom-right corner,
#' or `NULL` for none (the callers turn `TRUE` into their default text).
#'
#' @return Invisibly, a list with `counts`, `n` and `percent`.
#' @keywords internal
stackedbar_draw <- function(counts, n, visit = dimnames(counts)[[3]],
                            group_names = NULL, group_names_short = NULL,
                            scale = "percent", main = "", xlab = NULL,
                            ylab = NULL, ylim = NULL, y_ticks = NULL,
                            col = NULL, greyscale = FALSE,
                            percent_labels = TRUE, col_percent = NULL,
                            cex_percent = NULL, digits = 0, bar_width = NULL,
                            cex_lab = 1, cex_axis = 1, cex_n_patients = 0.7,
                            cex_groups = NULL, missing_seg = NULL,
                            risk_table = FALSE, missing_nr = 0,
                            rotate_labels = FALSE, mar_custom = NULL,
                            xlab_line = NULL, ylab_line = 3.0,
                            risk_table_name_pos = NULL,
                            legend_position = "top", legend_title = NULL,
                            legend_offset = c(0, 0), legend_cex = 1,
                            legend_bty = "n", stat_footnote = NULL, ...) {

  note   <- if (is.character(stat_footnote)) stat_footnote
  n_lev  <- dim(counts)[1]
  n_grp  <- dim(counts)[2]
  n_time <- dim(counts)[3]
  levs   <- dimnames(counts)[[1]]

  groups <- dimnames(counts)[[2]]
  if (!is.null(group_names)) {
    if (length(group_names) != n_grp)
      stop("'group_names' must have one entry per group (", n_grp, ").")
    groups <- group_names
  }
  groups_short <- if (is.null(group_names_short)) groups else group_names_short

  percent <- sweep(counts, c(2, 3), n, "/") * 100
  percent[!is.finite(percent)] <- NA
  heights <- if (scale == "percent") percent else counts
  heights[is.na(heights)] <- 0

  # --- Colors ----------------------------------------------------------------
  # the missing segment is hatched in grey on white, so that it reads as
  # "no answer" in colour and in black-and-white alike; the colours go to the
  # other segments only
  is_miss <- seq_len(n_lev) %in% missing_seg
  n_col   <- sum(!is_miss)
  if (is.null(col)) {
    col <- if (isTRUE(greyscale)) {
      paste0("gray", round(40 + (50 / n_col) * seq_len(n_col)))
    } else {
      sci_palette(n_col, bars = TRUE)
    }
  }
  fill <- rep("white", n_lev)
  fill[!is_miss] <- rep(col, length.out = n_col)
  txt_col <- if (is.null(col_percent)) {
    rgb <- grDevices::col2rgb(fill) / 255
    ifelse(0.299 * rgb[1, ] + 0.587 * rgb[2, ] + 0.114 * rgb[3, ] > 0.6,
           "black", "white")
  } else {
    rep(col_percent, length.out = n_lev)
  }
  hatch_col <- "grey35"

  # --- Bar positions: one cluster of group bars per time point ---------------
  show_grp <- n_grp > 1 && n_time > 1
  if (n_time == 1L) {
    x_at   <- matrix(seq_len(n_grp), n_grp, 1)
    tick_at <- seq_len(n_grp)
    tick_labels <- groups
    if (is.null(bar_width)) bar_width <- 0.6
  } else {
    shift  <- 0.8 / n_grp
    offs   <- (seq_len(n_grp) - (n_grp + 1) / 2) * shift
    x_at   <- outer(offs, seq_len(n_time), "+")
    tick_at <- seq_len(n_time)
    tick_labels <- visit
    if (is.null(bar_width)) bar_width <- 0.85 * shift
  }

  if (is.null(xlab)) xlab <- if (n_time > 1) "Time" else if (n_grp > 1) "Group" else ""
  if (is.null(ylab)) ylab <- if (scale == "percent") "Percentage of patients" else "Number of patients"

  tops <- apply(heights, c(2, 3), sum)
  if (is.null(ylim)) {
    top  <- if (scale == "percent") max(100, tops) else max(tops)
    ylim <- c(0, if (top > 0) top * 1.04 else 1)
  }

  # --- Plot region -----------------------------------------------------------
  # the layout of boxplotSCI(), moved down by the group labels under the bars
  # and by rotated labels
  label_line  <- if (show_grp) 0.8 else 0
  lay <- sci_layout(n_time, n_grp, risk_table,
                    offset = label_line + if (rotate_labels) 3 else 0,
                    footnote = !is.null(note), labels = groups_short,
                    cex = cex_n_patients)
  show_legend <- !is.null(legend_position) && !identical(legend_position, "none")
  legend_side <- if (show_legend && is.character(legend_position) &&
                     legend_position %in% c("top", "right")) legend_position else ""

  # Legend size in margin lines, measured on the current device
  csi       <- graphics::par("csi")
  leg_txt_w <- max(graphics::strwidth(c(levs, legend_title), units = "inches",
                                      cex = legend_cex))
  leg_key_w <- 4 * graphics::strwidth("0", units = "inches", cex = legend_cex)
  top_lines <- if (legend_side == "top") {
    1.6 * legend_cex + if (is.null(legend_title)) 0 else 1.2 * legend_cex
  } else 0

  if (is.null(mar_custom)) {
    mar_custom <- lay$mar
    mar_custom[2] <- max(mar_custom[2], ylab_line + 1.6)
    # a legend on top or on the right may need more room than boxplotSCI() has
    mar_custom[3] <- max(mar_custom[3],
                         top_lines + if (nzchar(main)) 2.5 else 0.5)
    if (legend_side == "right")
      mar_custom[4] <- 1.5 + (leg_txt_w + leg_key_w) / csi
  }
  op <- graphics::par(mar = mar_custom)
  on.exit(graphics::par(op), add = TRUE)

  graphics::plot(NULL, xlim = c(0.5, max(tick_at) + 0.5), ylim = ylim,
                 yaxs = "i", xlab = "", ylab = "",
                 xaxt = "n", yaxt = "n", ...)
  graphics::title(main = main, line = top_lines + 0.8)
  usr <- graphics::par("usr")

  # Shrink a label size until the widest label fits into 'width' (user units)
  fit_cex <- function(cex, text, width) {
    min(cex, cex * 0.92 * width / max(graphics::strwidth(text, cex = cex)))
  }

  # --- Bars and percentage labels --------------------------------------------
  # an explicit 'cex_percent' is used as given; by default the labels are
  # sized to fit the bars, at most 0.8
  cex_pct <- if (is.null(cex_percent)) {
    fit_cex(0.8, paste0(formatC(100, format = "f", digits = digits), "%"),
            bar_width)
  } else cex_percent
  min_h <- graphics::strheight("0", cex = cex_pct) * 1.2
  edge_lwd <- 0.75   # outline of every segment
  for (j in seq_len(n_time)) {
    for (i in seq_len(n_grp)) {
      h <- heights[, i, j]
      if (sum(h) == 0) next
      top_y <- cumsum(h)
      bot_y <- top_y - h
      x0 <- x_at[i, j] - bar_width / 2
      x1 <- x_at[i, j] + bar_width / 2
      # coloured segments get a border in their own colour, as wide as the
      # outline of the hatched ones, so both are equally wide on any device;
      # white lines only between the segments
      # (empty segments are skipped: their border would show as a line)
      drawn <- h > 0
      graphics::rect(x0, bot_y[drawn], x1, top_y[drawn], col = fill[drawn],
                     border = ifelse(is_miss, hatch_col, fill)[drawn],
                     lwd = edge_lwd)
      inner <- which(h > 0)
      inner <- inner[-length(inner)]
      if (length(inner) > 0)
        graphics::segments(x0, top_y[inner], x1, top_y[inner], col = "white",
                           lwd = 0.5)
      hatched <- is_miss & h > 0
      if (any(hatched)) {
        graphics::rect(x0, bot_y[hatched], x1, top_y[hatched], density = 15,
                       angle = 45, col = hatch_col, border = NA, lwd = 0.5)
        # the outline again, over the hatching and the white line beneath it
        graphics::rect(x0, bot_y[hatched], x1, top_y[hatched], col = NA,
                       border = hatch_col, lwd = edge_lwd)
      }
      if (isTRUE(percent_labels)) {
        lab <- counts[, i, j] > 0 & h >= min_h
        if (any(lab)) {
          mid_y <- ((bot_y + top_y) / 2)[lab]
          txt   <- paste0(formatC(percent[lab, i, j], format = "f",
                                  digits = digits), "%")
          # a white patch behind labels on the hatching keeps them readable
          on_hatch <- is_miss[lab]
          if (any(on_hatch)) {
            w <- graphics::strwidth(txt[on_hatch], cex = cex_pct) * 1.2
            h <- graphics::strheight("0", cex = cex_pct) * 1.6
            graphics::rect(x_at[i, j] - w / 2, mid_y[on_hatch] - h / 2,
                           x_at[i, j] + w / 2, mid_y[on_hatch] + h / 2,
                           col = "white", border = NA)
          }
          graphics::text(x_at[i, j], mid_y, txt, col = txt_col[lab],
                         cex = cex_pct)
        }
      }
    }
  }
  graphics::box()

  # --- Axes ------------------------------------------------------------------
  if (is.null(y_ticks)) {
    graphics::axis(2, las = 1, cex.axis = cex_axis)
  } else {
    graphics::axis(2, at = y_ticks, las = 1, cex.axis = cex_axis)
  }
  graphics::axis(1, at = tick_at, labels = FALSE)
  graphics::axis(1, at = tick_at, labels = tick_labels, tick = FALSE,
                 line = label_line, cex.axis = if (rotate_labels) cex_axis else
                   fit_cex(cex_axis, tick_labels, 0.85),
                 las = if (rotate_labels) 2 else 1, gap.axis = 0.25)
  if (show_grp) {
    # an explicit 'cex_groups' is used as given; by default the labels shrink
    # from 'cex_n_patients' until they fit the bars
    cex_grp <- if (is.null(cex_groups)) {
      fit_cex(cex_n_patients, groups_short, 0.85 * shift)
    } else cex_groups
    graphics::mtext(rep(groups_short, n_time), side = 1, line = 0.2,
                    at = as.vector(x_at), cex = cex_grp)
  }
  graphics::mtext(ylab, side = 2, line = ylab_line, cex = cex_lab)

  # --- Patient numbers: the denominator of each bar --------------------------
  # rows as in boxplotSCI(): one number under each bar for a single time point,
  # one row per group over time
  if (risk_table) {
    lab_at <- risk_label_at(groups_short, cex_n_patients, risk_table_name_pos)
    if (n_time == 1L) {
      risk_row(n[, 1], line = lay$rows, at = tick_at, cex = cex_n_patients,
               missing_nr = missing_nr)
    } else {
      for (i in seq_len(n_grp)) {
        risk_row(n[i, ], line = lay$rows[i], at = tick_at,
                 label = if (n_grp > 1) groups_short[i], label_at = lab_at,
                 cex = cex_n_patients, missing_nr = missing_nr)
      }
    }
  }

  # --- x-axis label ----------------------------------------------------------
  if (is.null(xlab_line)) xlab_line <- lay$xlab_line
  graphics::mtext(xlab, side = 1, line = xlab_line, cex = cex_lab)
  draw_footnote(note, lay$note_line)

  # --- Legend: stacking order, bottom segment last (vertical) or first (top) -
  if (show_legend) {
    key_col     <- ifelse(is_miss, hatch_col, fill)
    key_density <- ifelse(is_miss, 15, NA)
    # solid keys get a border in their own colour (rect() refuses a vector
    # of NA borders)
    key_border  <- ifelse(is_miss, hatch_col, fill)
    legend_args <- list(legend = rev(levs), fill = rev(key_col),
                        density = rev(key_density), angle = 45,
                        border = rev(key_border),
                        title = legend_title, title.adj = 0,
                        bty = legend_bty, cex = legend_cex,
                        bg = if (legend_bty == "n") NA else "white",
                        box.col = "grey70")
    if (legend_side == "right") {
      do.call(graphics::legend,
              c(list(x = usr[2] + 0.01 * diff(usr[1:2]), y = usr[4], xpd = NA),
                legend_args))
    } else if (legend_side == "top") {
      legend_args$legend  <- levs
      legend_args$fill    <- key_col
      legend_args$density <- key_density
      legend_args$border  <- key_border
      legend_args$title.adj <- 0.5
      do.call(graphics::legend,
              c(list(x = mean(usr[1:2]), y = usr[4] + 0.01 * diff(usr[3:4]),
                     xjust = 0.5, yjust = 0, horiz = TRUE, xpd = NA),
                legend_args))
    } else if (is.numeric(legend_position) && length(legend_position) == 2L) {
      do.call(graphics::legend,
              c(list(x = legend_position[1], y = legend_position[2]), legend_args))
    } else {
      do.call(graphics::legend,
              c(list(x = legend_position, inset = legend_offset), legend_args))
    }
  }

  invisible(list(counts = counts, n = n, percent = percent))
}
