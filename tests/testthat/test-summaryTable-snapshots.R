
testthat::test_that("snapshots", {
  data <- data.frame(
    x = 1:12,
    y = rep(c("a","b", "c", "d"), 3),
    z = (1 - (1:12)/12),
    w = rep(c("x", "y", "z", NA), 3),
    g = rep(c("g1", "g2"), 6)
  )
  testthat::expect_snapshot_value(
    summaryTable(data),
    style="deparse"
  )
  testthat::expect_snapshot_value(
    summaryTable(data, group="g"),
    style="deparse"
  )
  testthat::expect_snapshot_value(
    summaryTable(data, vars="x", group="g"),
    style="deparse"
  )
  testthat::expect_snapshot_value(
    summaryTable(data, missing=T, missing_percent="both", ci=T, group="g"),
    style="deparse"
  )
  testthat::expect_snapshot_value(
    summaryTable(data, missing=T, missing_percent="both", ci=T, overall=F,
                 group="g"),
    style="deparse"
  )
  testthat::expect_snapshot_value(
    summaryTable(data, missing=T, missing_percent="both", ci=T, overall=F,
                 add_n=F, group="g"),
    style="deparse"
  )
  testthat::expect_snapshot_value(
    summaryTable(data, missing=T, missing_percent="both", ci=T, overall=F,
                 add_n=F, group="g"),
    style="deparse"
  )
  testthat::expect_snapshot_value(
    summaryTable(data, missing=T, missing_percent=T, ci=T, overall=F,
                 add_n=F, group="g"),
    style="deparse"
  )
  testthat::expect_snapshot_value(
    summaryTable(data, missing=T, missing_percent=T, ci=T, overall=F,
                 add_n=F, test=T, group="g"),
    style="deparse"
  )
})



