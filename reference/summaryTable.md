# Creates publication-ready summary tables

Creates publication-ready summary tables based on the gtsummary package.

## Usage

``` r
summaryTable(
  data,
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
  file_path = paste0("SummaryTable_", format(Sys.Date(), "%Y%m%d"), ".docx")
)
```

## Arguments

- data:

  A data frame or tibble containing the data to be summarized.

- vars:

  Variables to include in the summary table. Need to be specified with
  quotes, e.g. `"age"` or `c("age", "response")`. Default to all
  variables present in the data except `group`.

- group:

  A single column from `data`. Need to be specified with quotes, e.g.
  `"treatment"`. Summary statistics will be stratified according to this
  variable. Default to NULL.

- labels:

  A list containing the labels that should be used for the variables in
  the table. If NULL, labels are automatically taken from the dataset.
  If no label present, the variable name is taken.

- stat_cont:

  Summary statistic to display for continuous variables. Options include
  "median_IQR", "median_range" (default), "mean_sd", "mean_se" and
  "geomMean_sd". "geomMean_sd" shows the geometric mean with the
  geometric standard deviation, `exp(sd(log(x)))`, both `NA` if a value
  is zero or negative. The geometric SD is a factor close to 1 and is
  shown with at least 2 decimals.

- stat_cat:

  Summary statistic to display for categorical variables. Options
  include "n_percent" (default) and "n", and "n_N".

- continuous_as:

  Type for all the continuous variables. Can either be "continuous"
  (default) or "categorical".

- dichotomous_as:

  Type for the dichotomous variables. Can either be "categorical" (one
  row per level) or "dichotomous" (only one row with reference level
  (see argument `ref_level`), only works if the variable does not
  contain missing values, or if `missing = "FALSE"` or
  `missing_percent = FALSE`.

- continuous_as_categorical:

  A subset (vector) of continuous vars to be treated as categorical.
  Default is NULL.

- dichotomous_as_categorical:

  A subset (vector) of dichotomous vars to be treated as categorical.
  Default is NULL.

- ref_level:

  Specifies the reference level of a variable to display on a single
  row. Default is the first appearing level. The syntax is as follows:
  `ref_level = list(varname ~ "level to show")`.

- test:

  Logical. Indicates whether p-values are displayed (TRUE) or not
  (FALSE). Default to FALSE

- test_cont:

  Test type used to calculate the p-value for continuous variables. Only
  used if `test = TRUE`. Options include "t.test", "oneway.test",
  "kruskal.test" (default for more than two groups), "wilcox.test"
  (default for two groups).

- test_cat:

  Test type used to calculated the p-value for categorical variables.
  Only used if `test = TRUE`. Options include "fisher.test" (default),
  "chisq.test", "chisq.test.no.correct". For "fisher.test", if the exact
  algorithm runs out of workspace (FEXACT error, e.g. for variables with
  many levels), the workspace is increased and, if still insufficient, a
  Monte Carlo p-value (B = 100,000) is reported instead; this is
  indicated in the table footnote. It varies slightly between runs
  unless [`set.seed()`](https://rdrr.io/r/base/Random.html) is called
  before. If NULL, the function decides itself: "chisq.test.no.correct"
  for categorical variables with all expected cell counts \>=5, and
  "fisher.test" for categorical variables with any expected cell count
  \<5.

- ci:

  Logical. Indicates whether CI are displayed (TRUE) or not (FALSE).
  Default to FALSE.

- ci_cont:

  Confidence interval method for continuous variables. Only used if
  `ci = TRUE`. Options include "t.test" and "wilcox.test" (default).

- ci_cat:

  Confidence interval method for categorical variables. Options include
  "clopper.pearson" (default) "wilson", "wilson.no.correct", "wald",
  "wald.no.correct", "agresti.coull" and "jeffreys". If NULL, no CI will
  be displayed.

- conf_level:

  Numeric. Confidence level. Default to 0.95.

- digits_cont:

  Numeric. Digits for summary statistics and CI of continuous variables.
  Default to 1.

- digits_cat:

  Numeric. Digits for summary statistics and CI of categorical
  variables. Default to 0.

- missing:

  Logical. If TRUE (default), the missing values are shown.

- missing_percent:

  Indicates whether percentages for missings are shown (TRUE, default)
  or not (FALSE) for categorical variables. If "both", then both options
  are displayed next to each other.

- missing_text:

  String indicating text shown on missing row. Default to "Missing".

- overall:

  Logical. If TRUE, an additional column with the total is added to the
  table. Default to FALSE.

- add_n:

  Logical. If TRUE (default), an additional column with the total number
  of non-missing observations for each variable is added.

- as_flex_table:

  Logical. If TRUE (default) the gtsummary object is converted to a
  flextable object. Useful when rendering to Word.

- border:

  Logical. If TRUE, a border will be drawn around the table. Only
  available if flex_table = TRUE. Default is TRUE.

- word_output:

  Logical. If TRUE, the table is also saved in a word document.

- file_path:

  Character string. Specify the path of the Word document containing the
  table. Only used when `word_output` is TRUE. Needs to end with
  ".docx".

## Value

A table of class "`flextable`" or `c("tbl_summary", "gtsummary")`.
Optionally returns a .docx file in the specified folder.

## Details

Character variables (and a character `group`) are converted to factors
with natural level order: values starting with a number are sorted
numerically (e.g. "3", "10", "more than 10"), other values
alphabetically with embedded numbers compared numerically (e.g. "Arm 2"
before "Arm 10"). To control the order fully, supply a factor with the
desired levels.

## Examples

``` r

library(survival)
data("cancer")
summaryTable(data = cancer,vars = c("inst", "time","age", "ph.ecog"),
             labels = list(inst = "Institution code",
                           time = "Time",
                           age = "Age",
                           ph.ecog = "ECOG score"))


.cl-d8bad469{}.cl-8a796ab5{font-family:'DejaVu Sans';font-size:11pt;font-weight:bold;font-style:normal;text-decoration:none;color:rgba(0, 0, 0, 1.00);background-color:transparent;}.cl-56775354{font-family:'DejaVu Sans';font-size:7.2pt;font-weight:normal;font-style:normal;text-decoration:none;color:rgba(0, 0, 0, 1.00);background-color:transparent;vertical-align:3.74pt;}.cl-5430bca3{font-family:'DejaVu Sans';font-size:11pt;font-weight:normal;font-style:normal;text-decoration:none;color:rgba(0, 0, 0, 1.00);background-color:transparent;}.cl-07c8369e{margin:0;text-align:left;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:2pt;padding-top:2pt;padding-left:5pt;padding-right:5pt;line-height: 1.164;background-color:transparent;}.cl-79297332{margin:0;text-align:center;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:2pt;padding-top:2pt;padding-left:5pt;padding-right:5pt;line-height: 1.164;background-color:transparent;}.cl-c1334671{margin:0;text-align:left;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:5pt;padding-top:5pt;padding-left:5pt;padding-right:5pt;line-height: 1.164;background-color:transparent;}.cl-c3251262{margin:0;text-align:center;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:5pt;padding-top:5pt;padding-left:5pt;padding-right:5pt;line-height: 1.164;background-color:transparent;}.cl-c543f988{margin:0;text-align:left;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:5pt;padding-top:5pt;padding-left:15pt;padding-right:5pt;line-height: 1.164;background-color:transparent;}.cl-0e7c069b{margin:0;text-align:left;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:5pt;padding-top:5pt;padding-left:5pt;padding-right:5pt;line-height: 1.164;background-color:transparent;}.cl-5341ca9f{width:2.303in;background-color:transparent;vertical-align: middle;border-bottom: 1pt solid rgba(102, 102, 102, 1.00);border-top: 1pt solid rgba(102, 102, 102, 1.00);border-left: 1pt solid rgba(102, 102, 102, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-6851db6d{width:0.892in;background-color:transparent;vertical-align: middle;border-bottom: 1pt solid rgba(102, 102, 102, 1.00);border-top: 1pt solid rgba(102, 102, 102, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-bf84210f{width:2.805in;background-color:transparent;vertical-align: middle;border-bottom: 1pt solid rgba(102, 102, 102, 1.00);border-top: 1pt solid rgba(102, 102, 102, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 1pt solid rgba(102, 102, 102, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-2d334a6f{width:2.303in;background-color:transparent;vertical-align: top;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 1pt solid rgba(102, 102, 102, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-e3c1fe78{width:0.892in;background-color:transparent;vertical-align: top;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-1ef1f730{width:2.805in;background-color:transparent;vertical-align: top;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 1pt solid rgba(102, 102, 102, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-a954c55f{width:2.303in;background-color:transparent;vertical-align: top;border-bottom: 1pt solid rgba(102, 102, 102, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 1pt solid rgba(102, 102, 102, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-741d7cd4{width:0.892in;background-color:transparent;vertical-align: top;border-bottom: 1pt solid rgba(102, 102, 102, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-7cd05bca{width:2.805in;background-color:transparent;vertical-align: top;border-bottom: 1pt solid rgba(102, 102, 102, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 1pt solid rgba(102, 102, 102, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-c144196f{width:2.303in;background-color:transparent;vertical-align: middle;border-bottom: 0 solid rgba(255, 255, 255, 0.00);border-top: 0 solid rgba(255, 255, 255, 0.00);border-left: 0 solid rgba(255, 255, 255, 0.00);border-right: 0 solid rgba(255, 255, 255, 0.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-2490d356{width:0.892in;background-color:transparent;vertical-align: middle;border-bottom: 0 solid rgba(255, 255, 255, 0.00);border-top: 0 solid rgba(255, 255, 255, 0.00);border-left: 0 solid rgba(255, 255, 255, 0.00);border-right: 0 solid rgba(255, 255, 255, 0.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-4e995666{width:2.805in;background-color:transparent;vertical-align: middle;border-bottom: 0 solid rgba(255, 255, 255, 0.00);border-top: 0 solid rgba(255, 255, 255, 0.00);border-left: 0 solid rgba(255, 255, 255, 0.00);border-right: 0 solid rgba(255, 255, 255, 0.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}


Characteristic
```
