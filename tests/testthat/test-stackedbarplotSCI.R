test_that("levels of one variable are counted per group and time point", {
  d <- hb_fixture()
  res <- draw_quietly(stackedbarplotSCI(d, hb_cat, order = visit_nr, group = Arm))
  for (g in c("Arm A", "Arm B")) for (t in 1:9) {
    x <- d$hb_cat[d$Arm == g & d$visit_nr == t]
    truth <- table(factor(x, levels = c("High", "Low", "Normal")))
    expect_equal(as.vector(res$counts[, g, as.character(t)]), as.vector(truth))
    expect_equal(res$n[g, as.character(t)], sum(!is.na(x)))
  }
  expect_equal(unname(apply(res$percent, c(2, 3), sum)),
               matrix(100, 2, 9))
})

test_that("quoted and bare column names give the same result", {
  d <- hb_fixture()
  a <- draw_quietly(stackedbarplotSCI(d, hb_cat, order = visit_nr, group = Arm))
  b <- draw_quietly(stackedbarplotSCI(d, "hb_cat", order = "visit_nr", group = "Arm"))
  expect_equal(a, b)
})

test_that("time points are ordered numerically, factor levels are kept", {
  d <- three_arm_fixture()
  d$visit[d$visit == "Visit 4"] <- "Visit 10"
  res <- draw_quietly(stackedbarplotSCI(d, grade, order = visit, group = arm))
  expect_equal(dimnames(res$counts)[[3]],
               c("Visit 1", "Visit 2", "Visit 3", "Visit 10"))
  d$grade <- factor(d$grade, levels = c("G4", "G3", "G2", "G1"))
  res <- draw_quietly(stackedbarplotSCI(d, grade, order = visit, group = arm))
  expect_equal(dimnames(res$counts)[[1]], c("G4", "G3", "G2", "G1"))
})

test_that("missing values are dropped or shown as their own segment", {
  d <- three_arm_fixture()
  res <- draw_quietly(stackedbarplotSCI(d, grade, group = arm, missing = TRUE,
                                        missing_text = "Unknown"))
  expect_equal(dimnames(res$counts)[[1]][5], "Unknown")
  expect_equal(sum(res$counts["Unknown", , ]), sum(is.na(d$grade)))
  expect_equal(sum(res$n), nrow(d))
  res <- draw_quietly(stackedbarplotSCI(d, grade, group = arm))
  expect_equal(sum(res$n), sum(!is.na(d$grade)))
})

test_that("several Yes/No columns are counted against the number of patients", {
  ae <- data.frame(id      = c(1, 1, 2, 3, 4, 5),
                   arm     = c("A", "A", "A", "B", "B", "B"),
                   fatigue = c("Yes", "No", "No", "Yes", NA, "Yes"),
                   nausea  = c("Yes", "Yes", "No", "No", "Yes", "No"))
  res <- draw_quietly(stackedbarplotSCI(ae, var = c("fatigue", "nausea"),
                                        group = arm, id = id))
  expect_equal(res$counts[, "A", 1], c(fatigue = 1, nausea = 2))
  expect_equal(res$counts[, "B", 1], c(fatigue = 2, nausea = 1))
  expect_equal(res$n[, 1], c(A = 2, B = 3))     # distinct patients
  expect_equal(res$percent["nausea", "A", 1], 100)

  ae$nausea[1] <- "maybe"
  expect_error(stackedbarplotSCI(ae, var = c("fatigue", "nausea"), group = arm),
               "Yes' / 'No")
})

test_that("informative errors", {
  d <- hb_fixture()
  expect_error(stackedbarplotSCI(d, nope), "doesn't exist")
  expect_error(draw_quietly(stackedbarplotSCI(d, hb_cat, group = Arm,
                                              group_names = "only one")),
               "one entry per group")
  expect_error(stackedbarplotSCI(d, hb_cat, level_names = c("a", "b")),
               "one entry per segment")
})
test_that("categories, time points and groups are in natural order", {
  set.seed(5)
  d <- data.frame(
    id     = rep(1:24, each = 3),
    visit  = rep(c("Cycle 2 Day 1", "Cycle 1 Day 15", "Cycle 1 Day 1"), 24),
    arm    = rep(c("Arm 10", "Arm 2"), each = 36),
    cycles = sample(1:12, 72, replace = TRUE),
    pct    = sample(c("> 90%", "20-90%", "< 20%"), 72, replace = TRUE)
  )
  res <- draw_quietly(stackedbarplotSCI(d, cycles, order = visit, group = arm))
  expect_equal(dimnames(res$counts)[[1]], as.character(sort(unique(d$cycles))))
  expect_equal(dimnames(res$counts)[[3]],
               c("Cycle 1 Day 1", "Cycle 1 Day 15", "Cycle 2 Day 1"))
  expect_equal(dimnames(res$counts)[[2]], c("Arm 2", "Arm 10"))

  res <- draw_quietly(stackedbarplotSCI(d, pct, group = arm))
  expect_equal(dimnames(res$counts)[[1]], c("< 20%", "20-90%", "> 90%"))
})

test_that("factor categories, time points and groups keep their level order", {
  d <- data.frame(
    visit = factor(rep(c("B", "A"), 10), levels = c("B", "A")),
    arm   = factor(rep(c("Arm 2", "Arm 10"), each = 10), levels = c("Arm 10", "Arm 2")),
    grade = factor(rep(c("G1", "G2"), 10), levels = c("G2", "G1"))
  )
  res <- draw_quietly(stackedbarplotSCI(d, grade, order = visit, group = arm))
  expect_equal(dimnames(res$counts)[[1]], c("G2", "G1"))
  expect_equal(dimnames(res$counts)[[2]], c("Arm 10", "Arm 2"))
  expect_equal(dimnames(res$counts)[[3]], c("B", "A"))
})

test_that("the missing segment is hatched in grey and takes no colour", {
  d <- three_arm_fixture()
  rects <- drawn_calls(stackedbarplotSCI(d, grade, group = arm, missing = TRUE),
                       "C_rect")
  fills <- unique(unlist(lapply(rects, `[[`, "col")))
  fills <- fills[!is.na(fills)]                # the outline of the hatching
  # four grades: the bar palette, plus white under the hatching of "Missing"
  expect_setequal(setdiff(fills, "white"), sci_palette(4, bars = TRUE))
  expect_true("white" %in% fills)
  hatch <- drawn_calls(stackedbarplotSCI(d, grade, group = arm, missing = TRUE),
                       "C_segments")
  expect_true(any(vapply(hatch, function(a) identical(a$col, "grey35"), TRUE)))
  # no missing segment, no hatching
  hatch <- drawn_calls(stackedbarplotSCI(d, grade, group = arm), "C_segments")
  expect_false(any(vapply(hatch, function(a) identical(a$col, "grey35"), TRUE)))
})

test_that("the bar palette leaves out the lightest shade", {
  expect_false("#FFE3E3" %in% sci_palette(3, bars = TRUE))
  expect_equal(sci_palette(1, bars = TRUE), "#E4002B")
  expect_length(sci_palette(7, bars = TRUE), 7)
  # boxes and lines are unchanged
  expect_equal(sci_palette(3), c("#FFE3E3", "#F4B9C2", "#E4002B"))
})

test_that("cex_groups sets the size of the group labels beneath the bars", {
  d <- hb_fixture()
  grp_cex <- function(...) {
    mt <- drawn_calls(stackedbarplotSCI(d, hb_cat, visit_nr, group = Arm, ...),
                      "C_mtext")
    # the group labels are the mtext calls drawing the arm names
    labs <- Filter(function(a) any(a[[1]] %in% levels(factor(d$Arm))), mt)
    unique(vapply(labs, `[[`, 0, 8))
  }
  expect_equal(grp_cex(cex_groups = 1.1), 1.1)
  expect_true(grp_cex() <= 0.7)
})

test_that("plotByVisit hatches the missing segment as well", {
  d <- hb_fixture()
  tbl <- summaryByVisit(d, vars = "hb_cat", visit = "visit", group = "Arm",
                        as_flex_table = FALSE)
  res <- draw_quietly(plotByVisit(tbl, "hb_cat", missing = TRUE))
  expect_equal(tail(dimnames(res$counts)[[1]], 1), "Missing")
  hatch <- drawn_calls(plotByVisit(tbl, "hb_cat", missing = TRUE), "C_segments")
  expect_true(any(vapply(hatch, function(a) identical(a$col, "grey35"), TRUE)))
})

test_that("empty segments are not drawn (their border would show as a line)", {
  d <- three_arm_fixture()
  rects <- drawn_calls(stackedbarplotSCI(d, grade, order = visit, group = arm,
                                         missing = TRUE), "C_rect")
  flat <- vapply(rects, function(a) any(a[[2]] == a[[4]]), TRUE)
  expect_false(any(flat))
})
