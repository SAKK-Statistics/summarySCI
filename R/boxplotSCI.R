#' Boxplot over time
#'
#' Generates boxplots over time for one or multiple sub-groups.
#'
#' The box spans the first to the third quartile with the median inside,
#' computed as in the summary tables ([summaryTable()], [summaryByVisit()]:
#' `quantile(type = 2)`), so that a boxplot and a `"median_IQR"` table show
#' the same numbers. (`boxplot()` itself draws Tukey's hinges, which can differ
#' slightly.) The whiskers reach the most extreme values within `range` (1.5 by
#' default) times the box length from the box; values beyond are drawn as
#' points.
#'
#' @param data A data frame or tibble containing the data to be plotted.
#' @param var Name of the column in `data` indicating the measurement to be
#' plotted. Supports bare or quoted column names.
#' @param order Name of the column in `data` containing the time points of interest.
#' The time points can be either numeric, character, or a factor.
#' If the time points are factors, the factor levels must be in the correct
#' chronological order for plotting. If left empty, the function will assume
#' a single time point. If character, they need to be able to be ordered by
#' numerical logic.
#' @param visit Name of the column in `data` containing descriptive labels
#' for the time points. Optional.
#' @param group Name of the column in `data` containing the grouping variables
#' (e.g., treatment arms). If left empty, the function will assume a single group.
#' @param group_names A character vector containing the names of the groups
#' to be displayed in the legend. The order must match `levels(factor(data$group))`.
#' Default is `NULL`, which falls back to the group names found in the data.
#' @param group_names_short A character vector containing short names or abbreviations
#' for the groups, to be displayed below the x-axis near the patient counts.
#' Optional. Defaults to `group_names`.
#' @param main Title of the plot. Defaults to `""` (no title).
#' @param xlab A label for the x-axis. Default is `"Time"` if there are multiple
#' time points, otherwise defaults to `"Group"`.
#' @param ylab A label for the y-axis. Default is `"Variable"`.
#' @param ylim The y-axis limits of the plot as a numeric vector of length 2.
#' Default is `NULL`, which adds a 10% padding buffer above and below the data range.
#' @param y_ticks A numeric vector specifying the explicit tick positions on the
#' y-axis. Default is `NULL`, which places about 5 ticks at round values within
#' the y-axis limits, as in the other plots of the package.
#' @param col A character vector of hex colors or color names to use for the boxes.
#' Default is `NULL`, which automatically applies the SCI color palette.
#' @param cex_lab A numeric value specifying the font size of the main axis labels. Default is `1`.
#' @param cex_axis A numeric value specifying the font size of the axis tick marks. Default is `1`.
#' @param cex_n_patients A numeric value specifying the font size of the sample size
#' labels and numbers displayed beneath the horizontal axis. Default is `0.7`.
#' @param boxwex Scale factor for the width of the boxes. Default is `NULL`, which
#' scales the box flexibly to the size of total timepoints and groups.
#' @param shift A numeric value indicating the distance between adjacent boxes
#' within a timepoint cluster. Default is `NULL`, which dynamically sets spacing to
#' `boxwex * 1.15`.
#' @param mar_custom A numeric vector indicating the plot margins to be used in
#' the form `c(bottom, left, top, right)`. Default is `NULL`, which dynamically
#' calculates spacing so that stacked sample-size rows are never clipped.
#' @param xlab_line A numeric value indicating the margin line offset for the x-axis label.
#' Default is `NULL`, which calculates an adaptive offset based on the number of groups.
#' @param ylab_line A numeric value indicating the margin line offset for the y-axis label.
#' Default is `3.0`.
#' @param risk_table_name_pos Where the left-aligned group labels of the risk
#' table start, in margin lines left of the plot region (like `ylab_line`),
#' e.g. `4`. Default is `NULL`, which places them so that the longest label
#' ends just left of the plot region; the left margin is widened to fit them.
#' @param lines A numeric vector indicating the vertical coordinates where horizontal
#' reference lines will be plotted. Optional.
#' @param lty A numeric vector of length 1 or of the same length as `lines`
#' indicating the line type to be plotted. Default is `1` (solid).
#' @param col_lines A character vector of length 1 or of the same length as
#' `lines` indicating the color of the reference lines. Default is `"grey"`.
#' @param legend_position Position of the legend box. Options include standard base R
#' keywords (e.g., `"topright"`, `"topleft"`, `"bottom"`) or manual numeric coordinate pairs
#' `c(x, y)`. Default is `"topright"`.
#' @param legend_offset A numeric vector of length 2 specifying an `inset` to nudge the
#' legend position away from plot elements. Default is `c(0, 0)`.
#' @param legend_cex A numeric value specifying the font and element scaling size
#' inside the legend box. Default is `1`.
#' @param legend_bty The type of box border to be drawn around the legend.
#' Allowed values are `"n"` (transparent/no border, the default) and `"o"` (standard box frame).
#' @param risk_table A logical toggle switch enabling the patient numbers
#' (non-missing observations of `var`) beneath the x-axis: one row per group
#' over time, or one number under each box for a single time point.
#' Default is `NULL`, which shows them over time but not for a single time
#' point; `TRUE` shows them in both cases, `FALSE` in neither.
#' @param missing_nr A numeric or character value indicating how zero-count patient
#' sizes on the x-axis should be displayed. Default is `0`. Can also be set to `NA`.
#' @param color_time A logical toggle switch enabling legacy timepoint colorization. Supports
#' legacy use, where, for a single timepoint, multiple groups were used as "timepoint" variable.
#' If set to `TRUE`, it treats timepoints as individual categories,applying sequential coloring
#' and rendering a matching tracking legend. Default is `FALSE`.
#' @param stat_footnote Show what the plot displays as a footnote in the
#' bottom-right corner, beneath the x-axis title: `TRUE` for the default text
#' (e.g. the definition of box and whiskers), a character string for a text of your own, or `FALSE` (the
#' default) for none.
#' @param ... Further graphical parameters passed on to `bxp()`, which draws
#' the boxes for `boxplot()`, e.g. `lwd`, `border`, `outline = FALSE` (no
#' points for outliers) or `range` (the whisker length, see above; `0` for
#' whiskers to the minimum and maximum).
#' @importFrom graphics par bxp axis mtext title legend abline
#' @importFrom grDevices colorRampPalette
#'
#' @examples
#' library(summarySCI)
#' data("hemoglobin_data")
#' boxplotSCI(data = hemoglobin_data,
#'                  var = hb,
#'                   order = visit_nr,
#'                   group = Arm,
#'                   group_names = c("Treatment (Arm A)", "Control (Arm B)"),
#'                   group_names_short = c("A", "B"),
#'                   # Title
#'                   main = "Hemoglobin over time",
#'                   # Col of boxes
#'                   col = c("lightblue", "orange"),
#'                   # X axis label
#'                   xlab = "Visits",
#'                   # Start of the risk table labels (margin lines left of the plot)
#'                   risk_table_name_pos = 3,
#'                   # Y axis label
#'                   ylab = "Score",
#'                   lines = c(90, 120, 160),
#'                   # Col of lines
#'                   col_lines = c("red", "grey", "red"),
#'                   # Type of lines
#'                   lty = c(2, 3, 2)
#' )
#'
#' @export

boxplotSCI <- function(data,
                              var,
                              order = NULL,
                              visit = NULL,
                              group = NULL,
                              group_names = NULL,
                              group_names_short = NULL,
                              main = "",
                              xlab = NULL,
                              ylab = "Variable",
                              ylim = NULL,
                              y_ticks = NULL,
                              col = NULL,
                              cex_lab = 1,
                              cex_axis = 1,
                              cex_n_patients = 0.7,
                              boxwex = NULL,
                              shift = NULL,
                              mar_custom = NULL,
                              xlab_line = NULL,
                              ylab_line = 3.0,
                              risk_table_name_pos = NULL,
                              lines = NULL,
                              lty = NULL,
                              col_lines = NULL,
                              legend_position = "topright",
                              legend_offset = c(0, 0),
                              legend_cex = 1,
                              legend_bty = "n",
                              risk_table = NULL,
                              missing_nr = 0,
                              color_time = FALSE,
                              stat_footnote = FALSE,
                              ...) {

  # 1. Checks, input validation and graphical parameters
  if (missing(data)) stop("'data' must be specified.")
  data <- as.data.frame(data)
  # '...' goes to bxp(), which silently ignores names it does not know
  known <- c(names(formals(graphics::bxp)), names(par()), "range", "boxfill",
             outer(c("box", "med", "whisk", "staple", "out"),
                   c("lty", "lwd", "col", "pch", "cex", "bg"), paste0))
  unknown <- setdiff(names(list(...)), c(known, ""))
  if (length(unknown) > 0)
    warning("Unknown argument(s) ignored: ", paste(unknown, collapse = ", "),
            ".", call. = FALSE)

  # Accept quoted ("x") and unquoted (x) column names, like the other plots
  var   <- col_names(substitute(var),   function() var)
  group <- col_names(substitute(group), function() group)
  order <- col_names(substitute(order), function() order)
  visit <- col_names(substitute(visit), function() visit)

  if (length(var) != 1L || !var %in% colnames(data))
    stop("Specified target variable 'var' column not found.")
  missing_cols <- setdiff(c(group, order, visit), colnames(data))
  if (length(missing_cols) > 0)
    stop("Column(s) not found in 'data': ", paste(missing_cols, collapse = ", "), ".")

  group_number <- 1
  group_levels <- NULL
  if (!is.null(group)) {
    data[[group]] <- factor(data[[group]])
    group_levels  <- levels(data[[group]])
    group_number  <- length(group_levels)
  }

  if (is.null(group_names)) group_names <- group_levels
  if (is.null(group_names_short)) group_names_short <- group_names

  if (!is.null(order)) {
    if (is.character(data[[order]])) {
      data[[order]] <- factor(data[[order]], levels = unique(data[[order]]))
    }
    if (is.factor(data[[order]])) data[[order]] <- droplevels(data[[order]])
    master_timepoints <- sort(unique(data[[order]]))
  } else {
    master_timepoints <- 1
  }
  n_timepoints <- length(master_timepoints)
  # one label per time point (that of its first row)
  x_axis_labels <- if (is.null(visit) || is.null(order)) master_timepoints else
    as.character(tapply(as.character(data[[visit]]),
                        factor(data[[order]], levels = master_timepoints),
                        function(z) z[1L]))

  # patient numbers: by default over time only (single time points: none)
  if (is.null(risk_table)) risk_table <- !(is.null(order) || n_timepoints == 1)

  # Design and environment configurations
  if (is.null(xlab)) xlab <- ifelse(is.null(order) || n_timepoints == 1, "Group", "Time")

  # Dynamic layout tracking, shared with lineplotSCI() and stackedbarplotSCI()
  note <- footnote_text(stat_footnote,
                        box_note(if (is.null(list(...)$range)) 1.5 else list(...)$range))
  lay <- sci_layout(n_timepoints, group_number, risk_table,
                    footnote = !is.null(note), labels = group_names_short,
                    cex = cex_n_patients)
  if (is.null(xlab_line)) xlab_line <- lay$xlab_line

  # SCI color palette
  palette_n <- if (color_time && group_number == 1) n_timepoints else group_number

  if (is.null(col)) col <- sci_palette(palette_n)

  if (is.null(ylim)) {
    range_m <- range(data[[var]], na.rm = TRUE)
    ylim <- c(range_m[1] - 0.1 * abs(range_m[1]), range_m[2] + 0.1 * abs(range_m[2]))
  }
  # round tick values within the limits, as lineplotSCI() and stackedbarplotSCI()
  if (is.null(y_ticks)) {
    y_ticks <- pretty(ylim, n = 5)
    y_ticks <- y_ticks[y_ticks >= ylim[1] & y_ticks <= ylim[2]]
  }

  # Flexible Boxwex calculation
  if (is.null(boxwex)) {
    if (is.null(order) || n_timepoints == 1) {
      boxwex <- 0.65 - 0.15 * (min(group_number, 12) / 12)
    } else {
      if (group_number == 1) {
        boxwex <- 0.65 - 0.15 * (min(n_timepoints, 12) / 12)
      } else {
        target_cluster_width <- 0.85 - 0.15 * (min(n_timepoints, 12) / 12)
        boxwex <- target_cluster_width / (1.15 * (group_number - 1) + 1)
      }
    }
  }
  if (is.null(shift))  shift  <- boxwex * 1.15

  # Dynamic Margins calculation
  if (is.null(mar_custom)) {
    current_margins <- lay$mar
  } else {
    current_margins <- mar_custom
  }
  # restore the user's graphical parameters when the function exits
  op <- par(mar = current_margins)
  on.exit(par(op), add = TRUE)

  group_offsets <- (1:group_number - (group_number + 1) / 2) * shift

  # 2. Rendering loop

  if (is.null(order) || n_timepoints == 1) {
    # without a grouping variable, a single box of all observations
    values <- if (is.null(group)) list(data[[var]]) else
      split(data[[var]], data[[group]])
    draw_boxes(values, col = col, ylim = ylim, boxwex = boxwex, ...)

    axis(side = 1, at = 1:group_number,
         labels = if (is.null(group)) "" else group_names, cex.axis = cex_axis)

    # patient numbers: one under each box
    if (risk_table) {
      has_value <- !is.na(data[[var]])
      n_counts <- if (is.null(group)) sum(has_value) else
        table(factor(data[[group]][has_value], levels = group_levels))
      risk_row(n_counts, line = lay$rows, at = 1:group_number,
               cex = cex_n_patients, missing_nr = missing_nr)
    }
  } else {
    for (g in 1:group_number) {
      g_subset <- if (is.null(group)) data else data[data[[group]] == group_levels[g], ]
      at_positions <- (1:n_timepoints) + group_offsets[g]

      current_box_col <- if (color_time && group_number == 1) col else col[g]

      draw_boxes(split(g_subset[[var]],
                       factor(g_subset[[order]], levels = master_timepoints)),
                 col = current_box_col, at = at_positions, add = (g > 1),
                 ylim = ylim, boxwex = boxwex,
                 xlim = c(0.5, n_timepoints + 0.5), ...)

      if (risk_table) {
        n_counts <- if (nrow(g_subset) > 0) {
          table(factor(g_subset[[order]][!is.na(g_subset[[var]])], levels = master_timepoints))
        } else {
          rep(0, n_timepoints)
        }
        risk_row(n_counts, line = lay$rows[g], at = 1:n_timepoints,
                 label = if (group_number > 1) group_names_short[g],
                 label_at = risk_label_at(group_names_short, cex_n_patients,
                                          risk_table_name_pos),
                 cex = cex_n_patients,
                 missing_nr = missing_nr)
      }
    }

    axis(side = 1, at = 1:n_timepoints, labels = x_axis_labels, cex.axis = cex_axis)
  }

  # 3. Margin texts, annotations and legend
  axis(2, at = y_ticks, labels = y_ticks, las = 1, cex.axis = cex_axis)

  title(main = main)
  title(xlab = xlab, line = xlab_line, cex.lab = cex_lab)
  title(ylab = ylab, line = ylab_line, cex.lab = cex_lab)
  draw_footnote(note, lay$note_line)

  # Show legend if multiple groups exist OR if there are multiple timepoints to track
  show_legend <- group_number > 1 || n_timepoints > 1

  if (show_legend) {
    if (group_number == 1 && color_time) {
      # Legacy Mode active: display distinct timepoint steps
      legend_labels <- x_axis_labels
      legend_col    <- col
    } else if (group_number == 1 && !color_time) {
      # Standard Single Group Longitudinal: display the cohort name or fall back to the tested variable name
      legend_labels <- if (!is.null(group_names)) group_names else var
      legend_col    <- col[1]
    } else {
      # Standard Multi-group setup
      legend_labels <- group_names
      legend_col    <- col
    }

    if (length(legend_position) == 1 && is.character(legend_position)) {
      legend(x = legend_position, inset = legend_offset, legend = legend_labels,
             fill = legend_col, cex = legend_cex, bty = legend_bty)
    } else {
      legend(x = legend_position[1] + legend_offset[1],
             y = legend_position[2] + legend_offset[2],
             legend = legend_labels, fill = legend_col, cex = legend_cex, bty = legend_bty)
    }
  }

  if (!is.null(lines)) {
    if (is.null(lty)) lty <- 1
    if (is.null(col_lines)) col_lines <- "grey"
    abline(h = lines, lty = lty, col = col_lines)
  }
}

# boxplot() with the box at the quartiles of the tables (quantile type 2)
# instead of Tukey's hinges; whiskers reach the most extreme values within
# 'range' box lengths of the box, the values beyond are outliers. 'values' is
# a list with the observations of each box; '...' goes to bxp().
draw_boxes <- function(values, col, range = 1.5, ...) {
  st <- lapply(values, function(x) {
    x <- x[!is.na(x)]
    if (length(x) == 0L)
      return(list(stats = rep(NA_real_, 5), conf = c(NA_real_, NA_real_),
                  out = numeric()))
    q   <- stats::quantile(x, c(0.25, 0.5, 0.75), type = 2, names = FALSE)
    lim <- if (range > 0) q[c(1, 3)] + c(-1, 1) * range * (q[3] - q[1]) else
      c(-Inf, Inf)
    inside <- x >= lim[1] & x <= lim[2]
    list(stats = c(min(x[inside]), q, max(x[inside])),
         conf  = q[2] + c(-1, 1) * 1.58 * (q[3] - q[1]) / sqrt(length(x)),
         out   = x[!inside])
  })
  st  <- unname(st)
  out <- lapply(st, `[[`, "out")
  z <- list(stats = vapply(st, `[[`, numeric(5), "stats"),
            conf  = vapply(st, `[[`, numeric(2), "conf"),
            n     = vapply(unname(values), function(x) sum(!is.na(x)), numeric(1)),
            out   = unlist(out, use.names = FALSE),
            group = rep(seq_along(out), lengths(out)),
            names = names(values))
  bxp(z, boxfill = col, xaxt = "n", yaxt = "n", ann = FALSE, ...)
  invisible(z)
}
