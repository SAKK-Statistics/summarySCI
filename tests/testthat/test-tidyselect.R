sbv_fixture <- function() {
  d <- hb_fixture()
  set.seed(7)
  d$score <- sample(c(1, 2, 10), nrow(d), replace = TRUE)   # numeric levels
  d
}

# TODO (RBO): I cannot use SummarizeByVisitSCI instead of summaryByVisit because
# I get a strange error whose origin I’m not sure about.
test_that("summarizeByVisitSCI: tidy selection works", {
  d <- sbv_fixture()
  expect_equal(
    summaryByVisit(d, vars = starts_with("hb") & ends_with("hb"),
                      group = Arm,  visit = "visit"),
    summaryByVisit(d, vars = hb, group = "Arm", visit = visit)
  )
    expect_equal(
    summarizeByVisitSCI(d, vars = starts_with("hb") & ends_with("hb"),
                      group = Arm,  visit = "visit", type="table"),
    summarizeByVisitSCI(d, vars = hb, group = "Arm", visit = visit, type="table")
  )
})


test_that("summarizeSCI: tidy selection works", {
  t <- data.frame(x=1:10,y=2:11,xx=3,yy=4)
  expect_equal(summarizeSCI(t, vars=x, group=y),
               summarizeSCI(t, vars="x", group="y"))
  expect_equal(summarizeSCI(t, vars=x),
               summarizeSCI(t, vars="x", group=NULL))
  vxy <- c("x","y")
  vy <- "y"
  expect_equal(summarizeSCI(t, vars=!!vxy, group=!!vy),
               summarizeSCI(t, vars="x", group="y"))
  expect_equal(summarizeSCI(t, vars=all_of(vxy), group=all_of(vy)),
               summarizeSCI(t, vars="x", group="y"))
})

test_that("tidyselect semantics work", {
  t <- data.frame(x=1:10,y=NA)
  expect_setequal(col_names_tidyselect(t,vars=c(x,y)), c("x","y"))
  expect_setequal(col_names_tidyselect(t,col_names_tidyselect(t,vars=c(x,y))), c("x","y"))
  expect_setequal(col_names_tidyselect(t,vars=c("x","y")), c("x","y"))
  expect_setequal(col_names_tidyselect(t,vars=all_of(c("x","y"))), c("x","y"))
  expect_equal(col_names_tidyselect(t,vars=NULL), NULL)
  expect_setequal(col_names_tidyselect(t,vars=-x), "y")
  expect_setequal(col_names_tidyselect(t,vars=c(x,x)), "x")
  expect_equal(col_names_tidyselect(t,vars=x|x), "x")
  expect_setequal(col_names_tidyselect(t,vars=any_of("z")|x), "x")
  expect_error(col_names_tidyselect(t,vars=z))

  # vars names stored in an external vector
  vars <- c("x","y")
  expect_warning(res <- col_names_tidyselect(t,vars=vars))
  expect_equal(res, c("x", "y"))
  expect_equal(col_names_tidyselect(t,vars=all_of(vars)),
               col_names_tidyselect(t, c("x","y")))
  expect_equal(col_names_tidyselect(t,vars=!!vars),
               col_names_tidyselect(t, c("x","y")))
  expect_equal(col_names_tidyselect(t,vars=!!vars[1:2]),
               col_names_tidyselect(t, c("x","y")))
  expect_equal(col_names_tidyselect(t,vars=(function() vars)()),
               col_names_tidyselect(t, c("x","y")))
}
)

test_that("summaryTable: tidy selection works", {
  t <- data.frame(x=1,y=2,xx=3,yy=4)
  expect_equal(summaryTable(t, vars=x),
               summaryTable(t, vars="x"))
  expect_equal(summaryTable(t, vars=x),
               summaryTable(t, vars=c("x","x")))
  expect_equal(summaryTable(t, vars=-xx),
               summaryTable(t, vars=c("x","y", "yy")))
  expect_equal(summaryTable(t, vars= x | starts_with("y")),
               summaryTable(t, vars=c("x","y","yy")))
  expect_error(summaryTable(t, vars=z))
  expect_error(summaryTable(t, vars="z"))

  # vars names stored in an external vector
  vars = c("x","y")
  expect_warning(res <- summaryTable(t, vars=vars))
  expect_equal(res, summaryTable(t, c(x,y)))
  expect_equal(summaryTable(t, vars=!!vars),
               summaryTable(t, c(x,y)))
  expect_equal(summaryTable(t, vars=all_of(vars)),
               summaryTable(t, c(x,y)))
})

test_that("summaryTable: group selection works", {
  t <- data.frame(x=1:10,y=2:11,xx=3,yy=4)
  expect_equal(summaryTable(t, vars="x", group=y),
               summaryTable(t, vars="x", group="y"))
  # group name in external vector
  g <- "y"
  expect_equal(summaryTable(t, vars="x", group=!!g),
               summaryTable(t, vars="x", group="y"))
})

test_that("summaryTable: warnings and errors on bad selections", {
  t <- data.frame(x=1:10,y=2:11,xx=3,yy=4)
  expect_error(summaryTable(t, vars="x", group=x|y))
  expect_message(summaryTable(t, vars=c(x,y), group=y))
})

