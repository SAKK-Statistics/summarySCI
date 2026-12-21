#' Creates publication-ready summary tables for data grouped, by visit
#'
#' @param data A data frame or tibble containing the data to be summarized.
#'
#' @param vars Variables to include in the summary table.
#' Need to be specified with quotes, e.g. `"age"` or `c("age", "response")`. Default to
#' all variables present in the data except `group`.
#'
#' @param group A single column from `data`.
#' Need to be specified with quotes, e.g. `"treatment"`.
#' Summary statistics will be stratified according to this variable.
#' Default to NULL. A maximum of 3 groups are currently supported.
#' Character variables and a character group are shown in natural order
#' (e.g. "2" before "10"); factors keep their level order.
#'
#' @param labels A list containing the labels that should be used for the
#' variables in the table, either named by variable
#' (e.g. `list(age = "Age (years)")`) or unnamed in the order of `vars`.
#' If NULL, labels are automatically taken from the dataset. If no label
#' present, the variable name is taken.
#'
#' @param stat_cont Summary statistic to display for continuous variables.
#' Options include "median_IQR", "median_range" (default), "mean_sd",
#' "mean_se" and "geomMean_sd".
#'
#' @param stat_cat Summary statistic to display for categorical variables.
#' Options include "n", "n_N" and "n_percent" (default).
#'
#' @param visit Name of the stratum for which summary statistics are
#' displayed by line. Typically, this would be `"visit"`.
#'
#' @param order A numerical variable defining the visit order. If NULL
#' (default), visits are sorted naturally (e.g. "Visit 2" before "Visit 10");
#' if `visit` is a factor, its level order is used instead.
#'
#' @param visitgroup A grouping variable for the stratum for which summary
#' statistics are displayed by line. Must be an ordered factor.
#' Typically, this would be a visit group such as e.g., baseline, follow-up etc.
#'
#' @param digits_cont Digits for summary statistics and CI of continuous
#' variables. Default to 1.
#'
#' @param digits_cat Digits for summary statistics and CI of categorical
#' variables. Default to 0.
#'
#' @param missing Logical. If TRUE (default), the missing values are shown
#' (only for categorical variables).
#'
#' @param missing_percent Indicates whether percentages for missings are shown
#' (TRUE, default)
#' or not (FALSE) for categorical variables.
#'  If "both", then both options are displayed next to each other.
#'
#' @param missing_text String indicating text shown on missing row. Default to
#' "Missing".
#'
#' @param add_n Logical. If TRUE, an additional column with the total
#' number of non-missing observations for each variable is added.
#' Default to TRUE.
#'
#' @param overall Logical. If TRUE, an additional column with the total is
#' added to the table. Ignored, if no groups are defined. Default to FALSE.
#'
#' @param continuous_as_categorical A subset (vector) of continuous vars to
#' be treated as categrical. Default is NULL.
#'
#' @param as_flex_table Logical. If TRUE (default) the gtsummary object is
#' converted to a flextable object. Useful when rendering to Word.
#'
#' @param border Logical. If TRUE, a border will be drawn around the table. Only
#' available if flex_table = TRUE. Default is TRUE.
#'
#' @param word_output Logical. If TRUE, the table is also saved in a word document.
#'
#' @param file_path Character string.
#' Specify the path of the Word document containing the table.
#' Only used when `word_output` is TRUE. Needs to end with ".docx".
#' Default to "SummaryByVisit_YYYYMMDD.docx" (today's date) in the working
#' directory.
#'
#' @return A table of class "`flextable`" or `c("tbl_strata_nested_stack", "tbl_stack", "gtsummary")`.
#' Optionally returns a .docx file in the specified folder.
#'
#' @examples
#' data("hemoglobin_data")
#' hb <- subset(hemoglobin_data, visit_nr <= 3)   # first 3 cycles, to keep it short
#'
#' # Hemoglobin by visit and arm, with an overall column
#' summaryByVisit(data = hb, vars = "hb", visit = "visit",
#'                group = "Arm", overall = TRUE,
#'                labels = list(hb = "Hemoglobin (g/L)"))
#'
#' @import cardx dplyr gtsummary forcats purrr
#' @importFrom Hmisc label
#' @importFrom stats sd t.test
#' @export


summaryByVisit<- function(data,
                          vars = NULL,
                          group = NULL,
                          labels = NULL,
                          stat_cont = "median_range",
                          stat_cat = "n_percent",
                          visit = "visit",
                          order = NULL,
                          visitgroup = NULL,
                          digits_cont=1,
                          digits_cat=0,
                          missing_percent=TRUE,
                          missing=TRUE,
                          missing_text = "Missing",
                          add_n = TRUE,
                          overall = FALSE,
                          continuous_as_categorical = NULL,
                          as_flex_table = TRUE,
                          border = TRUE,
                          word_output = FALSE,
                          file_path = paste0("SummaryByVisit_", format(Sys.Date(), "%Y%m%d"), ".docx")){


  vars <- col_names_tidyselect(data, {{ vars }})
  group <- col_names_tidyselect(data, {{ group }})
  visit <- col_names_tidyselect(data, {{ visit }})

  # TODO (RBO): ensure my tidyselect addition above
  # play nicely with this function.
  #initial checks (returns the labels named by vars, also for unnamed labels)
  chk <- check_summaryByVisit_args(
    data = data, vars = vars, group = group, labels = labels,
    stat_cont = stat_cont, stat_cat = stat_cat,
    visit = visit, order = order, visitgroup = visitgroup,
    digits_cont = digits_cont, digits_cat = digits_cat,
    missing_percent = missing_percent, missing = missing,
    missing_text = missing_text, add_n = add_n, overall = overall,
    continuous_as_categorical = continuous_as_categorical,
    as_flex_table = as_flex_table, border = border,
    word_output = word_output, file_path = file_path
  )

  # define selected continuous variables as categorical
  if (!is.null(continuous_as_categorical)){
    data[continuous_as_categorical] <- lapply(data[continuous_as_categorical], as.factor)
  }

  # if vars = NULL, take all the variables (except group if not NULL).
  if (is.null(vars)) {
    vars <- setdiff(names(data), c(group, visit))
  }

  # character variables (and a character group) as factors in natural order
  # ("2" before "10", "Arm 2" before "Arm 10"), as in summaryTable();
  # factors keep their level order
  chr_cols <- unique(c(vars, group))
  chr_cols <- chr_cols[vapply(data[chr_cols], is.character, logical(1))]
  data[chr_cols] <- lapply(data[chr_cols], as_natural_factor)

  # empty levels of the group are left out, as in summaryTable()
  empty <- if (!is.null(group))
    setdiff(levels(data[[group]]), as.character(data[[group]]))
  if (length(empty) > 0) {
    message("Empty level(s) of '", group, "' removed: ", paste(empty, collapse = ", "))
    data[[group]] <- droplevels(data[[group]])
  }

  # labels
  labels <- chk$labels
  labels <- vapply(
    vars,
    function(v) {
      l <- if (!is.null(labels) && v %in% names(labels)) labels[[v]] else NULL
      if (is.null(l) || is.na(l)) l <- attr(data[[v]], "label")
      l %||% v
    },
    character(1),
    USE.NAMES = FALSE
  )

  tbl_out <- NULL
  # footnote
  fn_list <- list()
  #
  for (v in 1:length(vars)){
  if (is.numeric(data[[vars[[v]]]])==TRUE){
    tbl0 <- summaryByVisitContinuous(data,
                   vars = !!vars[[v]],
                   group = !!group,
                   labels = labels[[v]],
                   stat_cont = stat_cont,
                   visit = !!visit,
                   order = order,
                   visitgroup = visitgroup,
                   digits_cont = digits_cont,
                   add_n = add_n,
                   overall = overall,
                   as_flex_table = FALSE,
                   border = FALSE,
                   word_output = FALSE,
                   file_path = NULL)
  }
  else{
    tbl0 <- summaryByVisitCategorical(data,
                                         vars = !!vars[[v]],
                                         group = !!group,
                                         labels = labels[[v]],
                                         stat_cat = stat_cat,
                                         visit = !!visit,
                                         order = order,
                                         visitgroup = visitgroup,
                                         digits_cat = digits_cat,
                                         missing_percent = missing_percent,
                                         missing = missing,
                                         missing_text = missing_text,
                                         add_n = add_n,
                                         overall = overall,
                                         as_flex_table = FALSE,
                                         border = FALSE,
                                         word_output = FALSE,
                                         file_path = NULL)

  }
    # footnote
    fn_list[[v]] <- tbl0$table_styling$footnote_header
    #
    tbl0$table_body$tbl_indent_id1 <-as.numeric(tbl0$table_body$tbl_indent_id1)
    tbl_out <- if (is.null(tbl_out)) {
      tbl0
    } else {
      tbl_stack(list(tbl_out, tbl0))
    }
  }

  # footnote
  is_cont <- vapply(data[vars], is.numeric, logical(1))
  if (any(is_cont) && !all(is_cont)) {
    fh <- do.call(rbind, lapply(fn_list, function(x)
      x[!duplicated(x$column, fromLast = TRUE) & !x$remove & !is.na(x$footnote), ]))
    for (col in unique(fh$column)) {
      tbl_out <- modify_footnote_header(
        tbl_out,
        footnote = paste(unique(fh$footnote[fh$column == col]), collapse = "; "),
        columns  = all_of(col)
      )
    }
  }
  #

  # readable names of the statistics in the footnotes
  tbl_out <- tidy_stat_footnotes(tbl_out)

  # if flex_table is needed
  if(as_flex_table == TRUE | word_output == TRUE){
    if (border == TRUE){
      tbl_print <- FitFlextableToPage(gtsummary::as_flex_table(tbl_out)|>
                                        flextable::border_outer(part = "header")|>
                                        flextable::border_outer(part = "body") )
    } else {
      tbl_print <- FitFlextableToPage(gtsummary::as_flex_table(tbl_out))
    }
  } else {
    tbl_print <- tbl_out
  }


  if (word_output == TRUE) {
    save_word(tbl_print, file_path)
  }



  return(tbl_print)
}
