#' Creates publication-ready summary tables
#'
#' Creates publication-ready summary tables based on the gtsummary
#' package.
#'
#' @param data A data frame or tibble containing the data to be summarized.
#'
#' @param vars Variables to include in the summary table.
#' Need to be specified with quotes, e.g. `"age"` or `c("age", "response")`.
#' Default to
#' all variables present in the data except `group`.
#'
#' @param group A single column from `data`.
#' Need to be specified with quotes, e.g. `"treatment"`.
#' Summary statistics will be stratified according to this variable.
#' Default to NULL.
#'
#' @details Character variables (and a character `group`) are converted to
#' factors with natural level order: values starting with a number are sorted
#' numerically (e.g. "3", "10", "more than 10"), other values alphabetically
#' with embedded numbers compared numerically (e.g. "Arm 2" before "Arm 10").
#' To control the order fully, supply a factor with the desired levels.
#'
#' @param labels A list containing the labels that should be used for the
#' variables in the table. If NULL, labels are automatically taken from the
#' dataset. If no label present, the variable name is taken.
#'
#' @param stat_cont Summary statistic to display for continuous variables. Options
#' include "median_IQR", "median_range" (default), "mean_sd", "mean_se" and
#' "geomMean_sd".
#' "geomMean_sd" shows the geometric mean with the geometric standard
#' deviation, `exp(sd(log(x)))`, both `NA` if a value is zero or negative.
#' The geometric SD is a factor close to 1 and is shown with at least 2
#' decimals.
#'
#' @param stat_cat Summary statistic to display for categorical variables.
#' Options include "n_percent" (default) and "n", and "n_N".
#'
#' @param test Logical. Indicates whether p-values are displayed (TRUE)
#' or not (FALSE). Default to FALSE
#'
#' @param test_cont Test type used to calculate the p-value
#' for continuous variables. Only used if `test = TRUE`.
#' Options include "t.test", "oneway.test", "kruskal.test" (default for
#' more than two groups), "wilcox.test" (default for two
#' groups).
#'
#' @param test_cat Test type used to calculated the p-value
#' for categorical variables.  Only used if `test = TRUE`.
#' Options include "fisher.test" (default), "chisq.test", "chisq.test.no.correct".
#' For "fisher.test", if the exact algorithm runs out of workspace (FEXACT
#' error, e.g. for variables with many levels), the workspace is increased and,
#' if still insufficient, a Monte Carlo p-value (B = 100,000) is
#' reported instead; this is indicated in the table footnote. It varies
#' slightly between runs unless `set.seed()` is called before.
#' If NULL, the function decides itself: "chisq.test.no.correct" for categorical
#' variables with all expected
#' cell counts >=5, and "fisher.test" for categorical variables with
#' any expected cell count <5.
#'
#' @param continuous_as Type for all the continuous variables. Can either
#' be "continuous" (default) or "categorical".
#'
#' @param dichotomous_as Type for the dichotomous variables. Can either be
#' "categorical" (one row per level) or "dichotomous" (only
#' one row with reference level (see argument `ref_level`), only works if
#' the variable does not contain missing values, or if `missing = "FALSE"` or
#' `missing_percent = FALSE`.
#'
#' @param continuous_as_categorical A subset (vector) of continuous vars to be
#' treated as categorical. Default is NULL.
#'
#' @param dichotomous_as_categorical A subset (vector) of dichotomous vars to be
#' treated as categorical. Default is NULL.
#'
#' @param ref_level Specifies the reference level of a variable to display on a single row.
#' Default is the first appearing level. The syntax is as follows: `ref_level = list(varname ~ "level to show")`.
#'
#' @param ci Logical. Indicates whether CI are displayed (TRUE) or
#' not (FALSE). Default to FALSE.
#'
#' @param ci_cont Confidence interval method for continuous variables.
#'  Only used if `ci = TRUE`.
#' Options include "t.test" and "wilcox.test" (default).
#'
#' @param ci_cat Confidence interval method for categorical variables.
#' Options include "clopper.pearson" (default) "wilson", "wilson.no.correct",
#' "wald", "wald.no.correct", "agresti.coull" and "jeffreys".
#' If NULL, no CI will be displayed.
#'
#' @param conf_level Numeric. Confidence level. Default to 0.95.
#'
#' @param digits_cont Numeric. Digits for summary statistics and CI of continuous
#' variables. Default to 1.
#'
#' @param digits_cat Numeric. Digits for summary statistics and CI of categorical
#' variables. Default to 0.
#'
#' @param missing Logical. If TRUE (default), the missing values are shown.
#'
#'
#' @param missing_percent Indicates whether percentages for missings are shown
#' (TRUE, default)
#' or not (FALSE) for categorical variables.
#'  If "both", then both options are displayed next to each other.
#'
#' @param missing_text String indicating text shown on missing row. Default to
#' "Missing".
#'
#' @param overall Logical. If TRUE, an additional column with the total is
#' added to the table. Default to FALSE.
#'
#' @param add_n Logical. If TRUE (default), an additional column with the total
#' number of non-missing observations for each variable is added.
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
#'
#' @return A table of class "`flextable`" or `c("tbl_summary", "gtsummary")`.
#' Optionally returns a .docx file in the specified folder.
#'
#' @examples
#'
#' library(survival)
#' data("cancer")
#' summaryTable(data = cancer,vars = c("inst", "time","age", "ph.ecog"),
#'              labels = list(inst = "Institution code",
#'                            time = "Time",
#'                            age = "Age",
#'                            ph.ecog = "ECOG score"))
#' @import cardx dplyr gtsummary forcats
#' @importFrom Hmisc label
#' @importFrom stats sd t.test na.omit
#' @importFrom flextable autofit width flextable_dim
#' @importFrom officer read_docx
#' @export


summaryTable <- function(data,
                         vars = NULL,
                         group = NULL,
                         labels = NULL,
                         stat_cont = "median_range",
                         stat_cat = "n_percent",
                         continuous_as = "continuous",
                         dichotomous_as = "dichotomous",
                         continuous_as_categorical = NULL,
                         dichotomous_as_categorical = NULL,
                         ref_level = NULL,
                         test = FALSE,
                         test_cont = NULL,
                         test_cat = "fisher.test",
                         ci = FALSE,
                         ci_cont = "wilcox.test",
                         ci_cat = "clopper.pearson",
                         conf_level = 0.95,
                         digits_cont = 1,
                         digits_cat = 0,
                         missing = TRUE,
                         missing_percent = TRUE,
                         missing_text = "Missing",
                         overall = FALSE,
                         add_n = TRUE,
                         as_flex_table = TRUE,
                         border = TRUE,
                         word_output = FALSE,
                         file_path = paste0("SummaryTable_", format(Sys.Date(), "%Y%m%d"), ".docx")){

#
# Settings and input checks ----------------------------------------------------
#

  ## Data exists and is df -----
  if (missing(data)) {
    stop("'data' must be specified.")
  }
  data <- as.data.frame(data)



  ## group exists in data -----
  if (!is.null(group)) {
    if (!is.character(group) || length(group) != 1) {
      stop("'group' must be a single column name in quotes, e.g. group = \"treatment\".",
           call. = FALSE)
    }
    if (!group %in% names(data)) {
      stop("Column '", group, "' (given in 'group') was not found in 'data'.",
           call. = FALSE)
    }
  }

  ## vars exist in data -----
  if (!is.null(vars)) {
    if (!is.character(vars)) {
      stop("'vars' must be a character vector of column names, e.g. vars = c(\"age\", \"sex\").",
           call. = FALSE)
    }
    missing_vars <- setdiff(vars, names(data))
    if (length(missing_vars) > 0) {
      stop("The following column(s) given in 'vars' were not found in 'data': ",
           paste(missing_vars, collapse = ", "), ".",
           call. = FALSE)
    }
    # group should not also be summarized as a variable
    if (!is.null(group) && group %in% vars) {
      vars <- setdiff(vars, group)
      message("'", group, "' was removed from 'vars' because it is used as 'group'.")
    }
  }


  ## Test is TRUE only if group is given -----
  if(is.null(group) & test == TRUE){
    stop("Error: 'group' needs to be given for a test to be calculated.")
  }

  ## If missing_percent is both, missing is TRUE -----
  if(missing == FALSE & missing_percent == "both"){
    missing <- TRUE
  }

  ## If missing is FALSE, missing_percent is FALSE

  if(missing == FALSE){
    missing_percent <- FALSE
  }

  ## If missing percent is both, dichotomous_as is categorical -----
  if( missing_percent == "both"){
   dichotomous_as = "categorical"
  }

  ## var_missing -----
  ## If missing is FALSE, var_missing is no
  var_missing <- ifelse(missing == FALSE, "no", "ifany")

  # If missing is "both", var_missing is no
  var_missing <- ifelse(missing_percent == "both",
                        "no",
                        var_missing)


  ## If vars = NULL, take all the variables -----
  if (is.null(vars)) {
    vars <- setdiff(names(data), group)
  }
  check_no_dates(data, vars, group)


  # define selected continuous variables as categorical
  if (!is.null(continuous_as_categorical)){
    data[continuous_as_categorical] <- lapply(data[continuous_as_categorical], as.factor)
  }

  # fix cardx bug with ordered variables.
  is_ord <- vapply(data[vars], is.ordered, logical(1))
  data[vars[is_ord]] <- lapply(data[vars[is_ord]], function(x) {
    lab <- attr(x, "label")
    x <- factor(x, levels = levels(x), ordered = FALSE)
    attr(x, "label") <- lab
    x
  })

  ## Character variables -> factors with natural level order -----
  ## (otherwise "10" is sorted before "3"). Existing factors keep their order.
  chr_vars <- unique(c(vars, group))
  chr_vars <- chr_vars[vapply(data[chr_vars], is.character, logical(1))]
  data[chr_vars] <- lapply(data[chr_vars], as_natural_factor)

  # NEW
  ## Drop variables that are entirely NA -----
  all_na <- vapply(data[vars], function(x) all(is.na(x)), logical(1))
  if (any(all_na)) {
    for (v in vars[all_na]) {
      message(sprintf("Column %s was not considered because it only contains NA", v))
    }
    vars <- vars[!all_na]
  }

  if (length(vars) == 0) {
    stop("All columns selected only contain NA.")
  }

  ## Dichotomous variables to be shown as categorical -----
  dich_as_cat <- intersect(dichotomous_as_categorical, vars)

  ## Group as factor (drop empty levels) -----
  if (!is.null(group)) {
    data[[group]] <- as.factor(data[[group]])
    empty <- setdiff(levels(data[[group]]), unique(as.character(stats::na.omit(data[[group]]))))
    if (length(empty) > 0) {
      message("Empty level(s) of '", group, "' removed: ", paste(empty, collapse = ", "))
      data[[group]] <- droplevels(data[[group]])
    }
  }

  ## Group must have at least two levels -----
  if (!is.null(group)) {
    n_levels <- length(unique(stats::na.omit(data[[group]])))
    if (n_levels < 2) {
      stop("'group' must have at least two levels; '", group, "' has ", n_levels, ".",
           call. = FALSE)
    }
  }


  ## Summary stat for continuous and categorical variables -----
  stat_cont <- format_lookup[[stat_cont]]
  stat_cat <- format_lookup_cat[[stat_cat]]
  # digits per statistic: digits_cont, at least 2 for the geometric SD
  digits_cont_vec <- cont_digits(stat_cont, digits_cont)
  # digits per statistic: 0 for counts, digits_cat for percentages
  digits_cat_vec <- cat_digits(stat_cat, digits_cat)


  ## Type of CI for cat variables -----
  # if(!is.null(ci_cat)){

    # Clopper-Pearson is called "exact" in gtsummary
    if(ci_cat %in% c("clopper.pearson", "clopper-pearson")){
      ci_cat_gt <- "exact"
    } else if(ci_cat == "wilson" |
              ci_cat == "wilson.no.correct"|
              ci_cat == "wald"|
              ci_cat == "wald.no.correct" |
              ci_cat == "agresti.coull"|
              ci_cat == "jeffreys") {
      ci_cat_gt <- ci_cat
    }else{
      stop(paste0("The chosen CI method '", ci_cat, "' does not exist or is not yet implemented."))
    }
  # }


  ## Labels -----
  if(is.null(labels)){
    labels <- get_labels(data, vars)
  }

  ## Test for continuous variables ----

    if(length(unique(data[, group])) == 2 && is.null(test_cont)){
      test_cont = "wilcox.test"
    }

    if(length(unique(data[, group])) > 2 && is.null(test_cont)){
      test_cont = "kruskal.test"
    }

    test_list <- list(all_continuous() ~ test_cont)

  ## Test for categorical variables -----

    if (!is.null(test_cat)) {
      # fisher.test can fail with FEXACT workspace errors -> use robust wrapper
      test_cat_fun <- if (identical(test_cat, "fisher.test")) fisher_test_safe else test_cat
      test_list <- c(test_list, all_categorical() ~ test_cat_fun)
    }


  ## If no group, add a dummy group
  if(is.null(group)){
    data$dummygroup = "Overall"
    group <- "dummygroup"
  }

#
# data_missing_as_level ----------------------------------------------------
#

## dataset where missing values are considered a level

data_missing_as_level <- data

data_missing_as_level2 <-
  data |>
  mutate(across(all_of(vars), \(x)
    if(is.factor(x) || is.character(x) || ( anyNA(x) && all(x %in% c(0, 1, NA)))){
      l <- attr(x, "label")
      x <- forcats::fct_na_value_to_level(as.factor(x), level = missing_text)
      attr(x, "label") <- l
      x
    } else {
      x
    }
  ))

## make missing a level -----
for (i in vars) {

  if (is.factor(data_missing_as_level[[i]]) ||
      is.character(data_missing_as_level[[i]]) ||
      (anyNA(data_missing_as_level[[i]]) &&
       all(data_missing_as_level[[i]] %in% c(0, 1, NA))))
  {
    data_missing_as_level[[i]] <-
      forcats::fct_na_value_to_level(
        as.factor(data_missing_as_level[[i]]), level = missing_text
      )

    # The commented line below was used instead of the one above for the last (third)
    # condition of the if (so there was two branches).
    # I think in practice it is unnecessary, but
    # TODO (RBO): test that it is indeed necessary.
    #data_missing_as_level[[i]] <- forcats::fct_na_value_to_level(factor(data_missing_as_level[[i]]), level = missing_text)

    # TODO (RBO): the following reassignment of label can be done automatically
    # I think by using haven::as_factor() ---> ERRRRR actually maybe not
    # I’m not sure what that haven function does...
    if (!is.null(attr(data[[i]], "label"))) {
      Hmisc::label(data_missing_as_level[[i]]) <- attr(data[[i]], "label")
    }
  }
}

# TODO (RBO) why are they sometimes different?
if(!identical(data_missing_as_level, data_missing_as_level2)){
  print("--------------------------")
  str(data_missing_as_level)
  print("==============================")
  str(data_missing_as_level2)
  print("##############################")
}

data_missing_as_level <- data_missing_as_level2

data_missing_as_level <- droplevels(data_missing_as_level)

## Identify numeric variables -----
numeric_vars_2 <- intersect(vars, names(data_missing_as_level)[sapply(data_missing_as_level, is.numeric)])

## Identify dichotomous and continuous variables -----
if (length(numeric_vars_2) == 0) {
  # dichotomous_vars_2 <- character(0)
  continuous_vars_2 <- character(0)
}

# Note (RBO): this fails if `vars` is empty
# So we need to ensure it isn’t, higher up.
dichotomous_vars_2 <- vars[
  sapply(data_missing_as_level[vars], function(x) {
    values <- unique(as.character(na.omit(x)))
    length(values) == 2 && (
      setequal(values, c("0", "1")) ||
        setequal(tolower(values), c("no", "yes")) ||
        setequal(tolower(values), c("false", "true"))
    )
  })
]

  ### Continuous variables = numeric minus binary -----
  continuous_vars_2 <- setdiff(numeric_vars_2, dichotomous_vars_2)


## set the type of variable for data_missing_as_level
type_missing_as_level <- list()

### Append continuous variable types if any
if (length(continuous_vars_2) > 0) {
  type_missing_as_level <- append(type_missing_as_level, list(all_of(continuous_vars_2) ~ continuous_as))
}

### Append dichotomous variable types if any

if (dichotomous_as == "categorical" && length(dichotomous_vars_2) > 0) {
  type_missing_as_level <- append(type_missing_as_level, list(all_of(dichotomous_vars_2) ~ "categorical"))
}

### Selected dichotomous variables as categorical
if (length(dich_as_cat) > 0) {
  type_missing_as_level <- append(type_missing_as_level, list(all_of(dich_as_cat) ~ "categorical"))
}


## Set the variable type for missing not as level -----
numeric_vars <- intersect(vars, names(data)[sapply(data, is.numeric)])

if (length(numeric_vars) == 0) {
  # dichotomous_vars <- character(0)
  continuous_vars <- character(0)
}

dichotomous_vars <- vars[
  sapply(data[vars], function(x) {
    values <- unique(as.character(na.omit(x)))
    length(values) == 2 && (
      setequal(values, c("0", "1")) ||
        setequal(tolower(values), c("no", "yes")) ||
        setequal(tolower(values), c("false", "true"))
    )
  })
]

# Continuous variables = numeric minus binary
continuous_vars <- setdiff(numeric_vars, dichotomous_vars)

type <- list()

# Append continuous variable types if any
if (length(continuous_vars) > 0) {
  type <- append(type, list(all_of(continuous_vars) ~ continuous_as))
  }


# Append dichotomous variable types if any
if (dichotomous_as == "categorical" && length(dichotomous_vars) > 0) {
  type <- append(type, list(all_of(dichotomous_vars) ~ "categorical"))
}

# Selected dichotomous variables as categorical
if (length(dich_as_cat) > 0) {
  type <- append(type, list(all_of(dich_as_cat) ~ "categorical"))
}

## Overall column: must be added BEFORE add_ci(), otherwise Overall gets no CI
maybe_overall <- function(tbl, use = TRUE) {
  if (overall && use && group != "dummygroup") {
    gtsummary::add_overall(tbl, last = TRUE)
  } else {
    tbl
  }
}

# variables that have at least one empty group
vars_empty_groups <- data |>
  select(all_of(vars), all_of(group)) |>
  summarize(.by=all_of(group),
    across(all_of(vars), ~ all(is.na(.x)))
  ) |>
  summarize(
    across(all_of(vars), ~ any(.x))
  )
vars_empty_groups <- names(vars_empty_groups)[vars_empty_groups[1,] |> unlist()]

if(ci && length(vars_empty_groups)!=0) {
  warning("The following columns have at least one group with only missing ",
          "values: ",
          paste0(vars_empty_groups, collapse=", "),
          ". No confidence interval computed for them.")
}

# Note (RBO): I would have wanted to just put `setdiff(...)` as `include`
# parameter in `add_ci`, but in case it is empty, `add_ci` gets confused, hence
# having to add this condition `any_ci`.
# TODO (RBO): length() == 0 can be tested with rlang::is_empty
any_ci <- ci && (length(setdiff(vars, vars_empty_groups)) > 0)

maybe_add_ci <- function(tbl) {
  if (any_ci) {
    tbl |>
      add_ci(
        include = all_of(setdiff(vars, vars_empty_groups)),
        method = list(
          all_continuous() ~ ci_cont,
          all_categorical() ~ ci_cat_gt
        ),
        style_fun = list(
          all_continuous() ~ purrr::partial(style_number, digits = digits_cont),
          all_categorical() ~ purrr::partial(style_number, digits = digits_cat, scale = 100)
        ),
        conf.level = conf_level,
        statistic = list(
          all_continuous() ~ "[{conf.low}, {conf.high}]",
          all_categorical() ~ "[{conf.low}%, {conf.high}%]"))
  } else {
    tbl
  }
}

## Put the N column (from add_n) before the Overall column
n_before_overall <- function(tbl) {
  cols <- names(tbl$table_body)
  if (all(c("n", "stat_0") %in% cols)) {
    tbl <- gtsummary::modify_table_body(tbl, ~ dplyr::relocate(.x, "n", .before = "stat_0"))
  }
  tbl
}

# Table without missing or with missing but without percent -----
      tbl_noMissing_default <- gtsummary::tbl_summary(data = data,
                                           include = all_of(vars),
                                           label = labels,
                                           by = all_of(group),
                                           type = type,
                                           value = ref_level,
                                           statistic = list(all_continuous() ~ stat_cont,
                                                            all_categorical() ~ stat_cat),
                                           missing = var_missing,
                                           missing_text = missing_text,
                                           digits = list(all_categorical() ~ digits_cat_vec,
                                                         all_continuous() ~ digits_cont_vec)) |>
  maybe_overall() |> maybe_add_ci()|>
    add_stat(
      fns = everything() ~ add_by_n
    ) %>%
    modify_header(starts_with("add_n_stat") ~ "**N**") %>%
    modify_table_body(
      ~ purrr::reduce(
        .x = seq_len(length(unique(na.omit(data[, group])))),
        .init = .x,
        .f = ~ relocate(
          .x,
          !!paste0("add_n_stat_", .y),
          .before = !!paste0("stat_", .y)
        )
      )
    ) %>%
        modify_table_styling(columns = c(starts_with("add_n_stat_")), footnote = "N without missing values")



## Extract n values from the reference table -----

  n_values <- tbl_noMissing_default$table_body %>%
    filter(row_type == "label") %>%
    select(variable, starts_with("add_n_stat_"))


# Table with missing ------
tbl_missing_percent <- data_missing_as_level|>
  gtsummary::tbl_summary(by = all_of(group),
                         label = labels,
                         include = all_of(vars),
                         type = type_missing_as_level,
                         value = ref_level,
                         statistic = list(all_continuous() ~ stat_cont,
                                          all_categorical() ~ stat_cat),
                         missing_text = missing_text,
                         digits = list(all_categorical() ~ digits_cat_vec,
                                       all_continuous() ~ digits_cont_vec)) |>
  maybe_overall(use = missing_percent != "both") |> maybe_add_ci()  %>%
        modify_table_body(
          ~ .x %>%
            left_join(n_values, by = "variable") %>%
            mutate(
              across(
                starts_with("add_n_stat_"),
                ~ ifelse(row_type == "label", as.character(.x), NA_character_)
              )
            ) ) %>%

        modify_column_alignment(columns = c(starts_with("add_n_stat_")), align = "center") %>%
        modify_table_styling(columns = c(starts_with("add_n_stat_")), footnote = "N without missing values") %>%
        modify_header(starts_with("add_n_stat") ~ "**N**") %>%

        modify_table_body(
          ~ purrr::reduce(
            .x = seq_len(length(unique(na.omit(data[, group])))),
            .init = .x,
            .f = ~ relocate(
              .x,
              !!paste0("add_n_stat_", .y),
              .before = !!paste0("stat_", .y)
            )
          )
        )






# Table with (only) tests (only computed when requested)

if(group != "dummygroup" && isTRUE(test)){
  tbl_noMissing_short <- gtsummary::tbl_summary(data = data,
                                                      label = labels,
                                                      include = all_of(vars),
                                                      type = type,
                                                      value = ref_level,
                                                      missing = "no",
                                                      # missing = var_missing,
                                                      missing_text = missing_text,
                                                      by = all_of(group),
                                                      statistic = list(all_categorical() ~ stat_cat),
                                                      digits = list(all_categorical() ~ digits_cat_vec)
        ) |>
          add_p(pvalue_fun = label_style_pvalue(digits = 2),
                test = test_list) |>
          modify_column_hide(starts_with("stat_"))

}

#######################################################################

# Loops -----
 ## 1. missing_percent "both" -----
    if(missing_percent == "both"){

      if(overall == TRUE){

        tbl_return <-  tbl_merge(tbls = list(tbl_missing_percent, tbl_noMissing_default %>%
                                               add_n(last = TRUE) |>
                                   n_before_overall()),
                                 quiet = TRUE)

      } else{
     tbl_return <-  tbl_merge(tbls = list(tbl_missing_percent, tbl_noMissing_default), quiet = TRUE)
      }
    }

## 2. missing percent FALSE or missing FALSE ----
      	if(missing_percent == FALSE | missing == FALSE){

      	  if(overall == TRUE){
      	  tbl_return <- tbl_noMissing_default |>
      	    add_n(last = TRUE) |>
      	    n_before_overall() |>
      	    modify_table_styling(columns = c(starts_with("n")), footnote = "N without missing values")

      	  } else {
      	    tbl_return <- tbl_noMissing_default
      	  }
      	}

## 3. missing_percent TRUE -----
    if(missing_percent == TRUE){

        if(overall == TRUE){
          tbl_return <- tbl_missing_percent %>%
            add_n(last = TRUE) |>
            n_before_overall() |>
            modify_table_styling(columns = c(starts_with("n")), footnote = "N without missing values")
        } else{


        tbl_return <- tbl_missing_percent
        }
      }




## 4. test TRUE ----- other alternative,
if(test == TRUE){

  tbl_return <- tbl_merge(list(tbl_return, tbl_noMissing_short), quiet = TRUE) |>
    modify_table_body(~ {
      cols <- names(.x)
      # first column belonging to the overall block (N or Overall stat)
      ov <- grep("^(n|stat_0)(_\\d+)+$", cols)
      if (length(ov) > 0) {
        dplyr::relocate(.x, dplyr::starts_with("p.value"), .before = dplyr::all_of(cols[min(ov)]))
      } else {
        dplyr::relocate(.x, dplyr::starts_with("p.value"), .after = dplyr::last_col())
      }
    })
}

## 6. add_n FALSE -----
        if(add_n == FALSE){
          tbl_return <- tbl_return%>%
            modify_column_hide(starts_with("n") | starts_with("add_n"))
        }


## remove the spanning headers -----
      tbl_return <- tbl_return %>%
        remove_spanning_header()

## add spanning_headers if missing percent "both"
if(missing_percent == "both")
  tbl_return <- tbl_return %>%
  modify_spanning_header(c(#starts_with("stat_") &
    ends_with("_1")) ~ "**With missing**",
    c(#starts_with("stat_") &
      ends_with("_2") | ends_with("_2_1")) ~ "**Without missing**") %>%
  modify_table_styling(columns = c(starts_with("n_")), footnote = "N without missing values")


  # readable names of the statistics in the footnotes
  tbl_return <- tidy_stat_footnotes(tbl_return)

  # flex_table and word output ----

  if(as_flex_table == TRUE | word_output == TRUE){
    if (border == TRUE){
      tbl_print <- FitFlextableToPage(gtsummary::as_flex_table(tbl_return)|>
                                        flextable::border_outer(part = "header")|>
                                        flextable::border_outer(part = "body") )
    } else {
      tbl_print <- FitFlextableToPage(gtsummary::as_flex_table(tbl_return))
    }
  } else {
    tbl_print <- tbl_return
  }

  # Word output -----
  if (word_output == TRUE) {
    save_word(tbl_print, file_path)
  }

  # return table
  return(tbl_print)

}

