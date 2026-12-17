# Visual check of the changes on branch fixing-bugs:
#   - risk_table_name_pos (was xlab_position), now in margin lines
#   - risk table group labels left-aligned
#   - left margin widens for long group labels
#   - clear error for an invalid risk_table_name_pos
#   - boxplotSCI() warns about unknown arguments
#
# Run line by line (Ctrl+Enter) from the package folder and look at each plot.

devtools::load_all()   # the code of this branch, not the installed version

# --- Simulated trial: 2 arms, 5 visits, drop-outs, missing values -----------
set.seed(2026)
n_pat  <- 120
visits <- c("Baseline", "Week 4", "Week 8", "Week 12", "Week 16")

pat <- data.frame(
  id  = sprintf("P%03d", 1:n_pat),
  arm = sample(c("Arm A", "Arm B"), n_pat, replace = TRUE),
  last_visit = sample(3:5, n_pat, replace = TRUE, prob = c(0.15, 0.15, 0.7))
)

trial <- do.call(rbind, lapply(seq_len(n_pat), function(i) {
  p <- pat[i, ]
  v <- seq_len(p$last_visit)
  effect <- if (p$arm == "Arm B") -4 else -1.5
  data.frame(
    id = p$id, arm = p$arm,
    visit = visits[v], visit_nr = v,
    day = (v - 1) * 28,                           # time in days
    hb = round(rnorm(1, 128, 12) + effect * (v - 1) + rnorm(length(v), 0, 5)),
    ecog_score = pmin(2, pmax(0, round(rnorm(length(v),
                   0.4 + 0.15 * (v - 1) * (p$arm == "Arm B"), 0.6))))
  )
}))
trial$hb[sample(nrow(trial), 15)] <- NA
trial$ecog <- factor(trial$ecog_score, levels = 0:2,
                     labels = c("0 - fully active", "1 - restricted",
                                "2 - ambulatory"))
trial$ecog_score <- NULL
attr(trial$hb, "label")   <- "Hemoglobin (g/L)"
attr(trial$ecog, "label") <- "ECOG performance status"

# group names of different lengths
trial$arm_long <- ifelse(trial$arm == "Arm A", "Standard of care",
                         "Experimental treatment B")


# --- 1. Default: labels left-aligned, longest ends just left of the plot ---
boxplotSCI(trial, var = "hb", order = "visit_nr", visit = "visit",
           group = "arm")

# --- 2. Long names: the left margin widens, both labels start at the same x
boxplotSCI(trial, var = "hb", order = "visit_nr", visit = "visit",
           group = "arm_long")
lineplotSCI(trial, var = "hb", order = "visit_nr", visit = "visit",
            group = "arm_long", risk_table = TRUE)
stackedbarplotSCI(trial, var = "ecog", order = "visit_nr", visit = "visit",
                  group = "arm_long", risk_table = TRUE)

# --- 3. risk_table_name_pos in margin lines left of the plot --------------
# 1 = close to the plot, larger = further left
for (pos in c(1, 3, 5)) {
  boxplotSCI(trial, var = "hb", order = "visit_nr", visit = "visit",
             group = "arm", risk_table_name_pos = pos,
             main = paste("risk_table_name_pos =", pos))
}

# --- 4. Same value, same place, whatever the x-axis ----------------------
# the line plot over days has an x-axis from about -10 to 120; the labels
# still start 3 lines left of the plot, as in the bar plot
lineplotSCI(trial, var = "hb", order = "day", visit = "visit",
            group = "arm", risk_table = TRUE, risk_table_name_pos = 3,
            main = "lineplotSCI, x in days, risk_table_name_pos = 3")
stackedbarplotSCI(trial, var = "ecog", order = "visit_nr", visit = "visit",
                  group = "arm", risk_table = TRUE, risk_table_name_pos = 3,
                  main = "stackedbarplotSCI, risk_table_name_pos = 3")

# --- 5. Through the wrappers --------------------------------------------
res <- summarizeByVisitSCI(trial, vars = c("hb", "ecog"), group = "arm_long",
                           visit = "visit", order = "visit_nr",
                           plot_args = list(risk_table = TRUE,
                                            risk_table_name_pos = 4))
res$plots$hb
res$plots$ecog

# --- 6. Errors and warnings ----------------------------------------------
# invalid value: clear error
try(boxplotSCI(trial, var = "hb", order = "visit_nr", group = "arm",
               risk_table_name_pos = "left"))

# old name or a typo: warning instead of being silently ignored
boxplotSCI(trial, var = "hb", order = "visit_nr", group = "arm",
           xlab_position = 1)

# valid bxp() arguments: no warning
boxplotSCI(trial, var = "hb", order = "visit_nr", group = "arm",
           lwd = 2, medlwd = 3, outline = FALSE)
