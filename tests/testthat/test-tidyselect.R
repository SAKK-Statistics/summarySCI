

test_that("summarizeSCI: tidy selection works", {
  t <- data.frame(x=1,y=2,xx=3,yy=4)
  expect_equal(summarizeSCI(t, vars=x), summarizeSCI(t, vars="x"))
  expect_equal(summarizeSCI(t, vars=x), summarizeSCI(t, vars=c("x","x")))
  expect_equal(summarizeSCI(t, vars=-xx), summarizeSCI(t, vars=c("x","y", "yy")))
  expect_equal(summarizeSCI(t, vars= x | starts_with("y")), summarizeSCI(t, vars=c("x","y","yy")))
  expect_error(summarizeSCI(t, vars=z))
  expect_error(summarizeSCI(t, vars="z"))
  vars = c("x","y")
  expect_warning(res <- summarizeSCI(t, vars=vars))
  expect_equal(res, summarizeSCI(t, c(x,y)))
})

test_that("summarizeSCI: group selection works", {
  t <- data.frame(x=1:10,y=2:11,xx=3,yy=4)
  expect_equal(summarizeSCI(t, vars="x", group=y), summarizeSCI(t, vars="x", group="y"))
})

test_that("summaryTable: tidy selection works", {
  t <- data.frame(x=1,y=2,xx=3,yy=4)
  expect_equal(summaryTable(t, vars=x), summaryTable(t, vars="x"))
  expect_equal(summaryTable(t, vars=x), summaryTable(t, vars=c("x","x")))
  expect_equal(summaryTable(t, vars=-xx), summaryTable(t, vars=c("x","y", "yy")))
  expect_equal(summaryTable(t, vars= x | starts_with("y")), summaryTable(t, vars=c("x","y","yy")))
  expect_error(summaryTable(t, vars=z))
  expect_error(summaryTable(t, vars="z"))
  vars = c("x","y")
  expect_warning(res <- summaryTable(t, vars=vars))
  expect_equal(res, summaryTable(t, c(x,y)))
})

test_that("summaryTable: group selection works", {
  t <- data.frame(x=1:10,y=2:11,xx=3,yy=4)
  expect_equal(summaryTable(t, vars="x", group=y), summaryTable(t, vars="x", group="y"))
})
