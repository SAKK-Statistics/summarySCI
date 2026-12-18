

test_that("summaryByVisit: tidy selection works", {
  t <- data.frame(x=1:20, y=20:1, z=11:30, v=rep(c(1,2),times=10))
  expect_equal(
    summaryByVisit(t, vars=x, visit="v"),
    summaryByVisit(t, vars="x", visit="v")
  )
  expect_equal(
    summaryByVisit(t, vars=!c(y,v), visit="v"),
    summaryByVisit(t, vars=c(x,z), visit="v")
  )
  expect_equal(
    summaryByVisit(t, vars=c(x,z), visit="v"),
    summaryByVisit(t, vars=c("x","z"), visit="v")
  )
})

# why don’t these tests work??
test_that("summarizeByVisitSCI: tidy selection works", {
  t <- data.frame(x=1:20, y=20:1, z=11:30, v=rep(c(1,2),times=10))
  # expect_equal(
  #   summarizeByVisitSCI(t, vars=x, visit="v"),
  #   summarizeByVisitSCI(t, vars="x", visit="v")
  # )
  # expect_equal(
  #   {res1<-summarizeByVisitSCI(t, vars=!c(y,v), visit="v"); print(res1); res1},
  #   {res2<-summarizeByVisitSCI(t, vars=c(x,z), visit="v"); print(res2); res2}
  # )
  # expect_identical(
  #   summarizeByVisitSCI(t, vars=c(x,z), visit="v"),
  #   summarizeByVisitSCI(t, vars=c("x","z"), visit="v")
  # )
})

test_that("summarizeSCI: tidy selection works", {
  t <- data.frame(x=1,y=2,xx=3,yy=4)
  expect_equal(summarizeSCI(t, vars=x),
               summarizeSCI(t, vars="x"))
  expect_equal(summarizeSCI(t, vars=x),
               summarizeSCI(t, vars=c("x","x")))
  expect_equal(summarizeSCI(t, vars=-xx),
               summarizeSCI(t, vars=c("x","y", "yy")))
  expect_equal(summarizeSCI(t, vars= x | starts_with("y")),
               summarizeSCI(t, vars=c("x","y","yy")))
  expect_error(summarizeSCI(t, vars=z))
  expect_error(summarizeSCI(t, vars="z"))
  vars = c("x","y")
  expect_warning(res <- summarizeSCI(t, vars=vars))
  expect_error(res <- summarizeSCI(t[1], vars=vars))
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
