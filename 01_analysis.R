# =============================================================================
# Analysis script for:
#   "When AI Offers Scaffolding or Answers: Goal Framing Shapes First Graders'
#    Hypothetical Choice of AI Support but Does Not Reliably Shift Their Actual Choice"
#
# Reproduces every statistic reported in the main text and the Supplementary
# Material. Run from the repository root:   Rscript code/01_analysis.R
# Output: results/results.txt (all statistics, labelled by manuscript location)
#
# Input files (see codebook.md):
#   data/phase2_children.csv  one row per child in Phase 2 (N = 212)
#   data/phase2_trials.csv    one row per recorded trial (3,169 rows)
#
# Coding: choice variables 1 = scaffolding AI, 0 = answer-provision AI
#         mastery 1 = mastery-oriented framing, 0 = performance-evaluative framing
#         (odds ratios > 1 = higher odds of scaffolding under mastery-oriented framing)
# Packages: geepack (GEE)
# =============================================================================

suppressPackageStartupMessages({
  library(geepack)
})
set.seed(20251001)

dir.create("results", showWarnings = FALSE)
out <- file("results/results.txt", open = "wt")
say <- function(...) { txt <- sprintf(...); cat(txt, "\n"); writeLines(txt, out) }
hdr <- function(x) { say(""); say("==== %s ====", x) }
f2 <- function(x) formatC(x, format = "f", digits = 2)
f3 <- function(x) formatC(x, format = "f", digits = 3)
pv <- function(p) if (p < .001) "< .001" else paste("=", sub("^0", "", f3(p)))
pct <- function(x) formatC(100 * x, format = "f", digits = 1)

# ---------------------------------------------------------------- data ------
p1 <- NULL  # RQ1 uses the Phase 1 hypothetical choices stored in phase2_children.csv
p2 <- read.csv("data/phase2_children.csv", stringsAsFactors = FALSE)
tr <- read.csv("data/phase2_trials.csv", stringsAsFactors = FALSE)
stopifnot(!anyDuplicated(p2$child_id), all(tr$child_id %in% p2$child_id))
p1 <- p2[, c("hyp_mastery", "hyp_performance")]
tr <- tr[!is.na(tr$choice), ]
tr <- tr[order(tr$child_id, tr$position), ]

# child-level indices derived from the trial record
first_choice <- tapply(seq_len(nrow(tr)), tr$child_id, function(i) tr$choice[i][which.min(tr$position[i])])
prop_scaf    <- tapply(tr$choice, tr$child_id, mean)
n_trials     <- tapply(tr$choice, tr$child_id, length)
p2$first_choice <- as.numeric(first_choice[p2$child_id])
p2$prop_scaf    <- as.numeric(prop_scaf[p2$child_id])
p2$n_trials     <- as.numeric(n_trials[p2$child_id])
if (any(p2$prop_scaf == 0.5)) warning("Some children have an even split; predominant use undefined for them.")
p2$predominant  <- as.numeric(p2$prop_scaf > 0.5)
p2$pattern <- ifelse(p2$prop_scaf == 1, "Scaffolding on all recorded items",
              ifelse(p2$prop_scaf == 0, "Answer provision on all recorded items", "Switched at least once"))

d <- p2
d$judgment_matched  <- ifelse(d$mastery == 1, d$hyp_mastery, d$hyp_performance)
HAS_SENS <- all(!is.na(d$hyp_mastery) & !is.na(d$hyp_performance))
d$scenario_sensitive <- as.numeric(d$hyp_mastery != d$hyp_performance)
tr <- merge(tr, d[, c("child_id", "mastery", "baseline_reasoning", "baseline_confidence",
                      "scenario_sensitive")], by = "child_id")
tr <- tr[order(tr$child_id, tr$position), ]
tr$id <- as.integer(factor(tr$child_id))
M <- d$mastery == 1; P <- d$mastery == 0

gee_or <- function(fit, term) {
  s <- summary(fit)$coefficients
  b <- s[term, "Estimate"]; se <- s[term, "Std.err"]; p <- s[term, "Pr(>|W|)"]
  sprintf("b = %s, OR = %s, 95%% CI [%s, %s], p %s", f3(b), f2(exp(b)),
          f2(exp(b - 1.96 * se)), f2(exp(b + 1.96 * se)), pv(p))
}
gee <- function(formula, data) geeglm(formula, id = id, data = data, family = binomial, corstr = "exchangeable")
diff_ci <- function(x1, x0) {  # Wald CI for difference in proportions (x1 - x0)
  p1_ <- mean(x1); p0_ <- mean(x0)
  se <- sqrt(p1_ * (1 - p1_) / length(x1) + p0_ * (1 - p0_) / length(x0))
  dd <- p1_ - p0_
  sprintf("%s pp, 95%% CI [%s, %s]", pct(dd), pct(dd - 1.96 * se), pct(dd + 1.96 * se))
}
chi <- function(tab, correct = TRUE) {
  t <- suppressWarnings(chisq.test(tab, correct = correct))
  sprintf("chi2(%d) = %s, p %s", t$parameter, f2(t$statistic), pv(t$p.value))
}
kappa2 <- function(a, b) { po <- mean(a == b); pe <- mean(a) * mean(b) + (1 - mean(a)) * (1 - mean(b)); (po - pe) / (1 - pe) }
wilson <- function(x, n, z = 1.96) {
  p <- x / n; den <- 1 + z^2 / n
  c((p + z^2 / (2 * n) - z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))) / den,
    (p + z^2 / (2 * n) + z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))) / den)
}

# ------------------------------------------------------- Participants -------
hdr("Methods: Participants")
say("Phase 1 N = %s; Phase 2 N = %d (mastery n = %d, performance n = %d)",
    if (is.null(p1)) "not supplied" else nrow(p1), nrow(d), sum(M), sum(P))
say("Phase 2 sex: %s", paste(names(table(d$sex)), table(d$sex), collapse = ", "))
if ("age_years" %in% names(d) && any(!is.na(d$age_years))) say("Age M = %s, SD = %s", f2(mean(d$age_years, na.rm = TRUE)), f2(sd(d$age_years, na.rm = TRUE)))

# ------------------------------------------------ Preliminary / Table 2 -----
hdr("Results: Preliminary analyses and Table 2")
for (v in c("baseline_reasoning", "baseline_confidence")) {
  t <- t.test(d[[v]][M], d[[v]][P], var.equal = TRUE)
  sp <- sqrt(((sum(M) - 1) * var(d[[v]][M]) + (sum(P) - 1) * var(d[[v]][P])) / (nrow(d) - 2))
  say("%s: M = %s (%s) vs %s (%s), t(%d) = %s, p %s, d = %s", v,
      f2(mean(d[[v]][M])), f2(sd(d[[v]][M])), f2(mean(d[[v]][P])), f2(sd(d[[v]][P])),
      t$parameter, f2(t$statistic), pv(t$p.value), f2((mean(d[[v]][M]) - mean(d[[v]][P])) / sp))
}
if (HAS_SENS) say("Scenario sensitivity: %s%% vs %s%%, %s", pct(mean(d$scenario_sensitive[M])), pct(mean(d$scenario_sensitive[P])),
    chi(table(d$mastery, d$scenario_sensitive)))
say("Table 2: first actual choice (%% scaffolding) %s vs %s; predominant actual choice %s vs %s",
    pct(mean(d$first_choice[M])), pct(mean(d$first_choice[P])), pct(mean(d$predominant[M])), pct(mean(d$predominant[P])))
cm <- cor(d[, c("baseline_reasoning", "baseline_confidence", "first_choice", "predominant")])
say("Correlations (full sample; Pearson / point-biserial / phi):")
say("  r(1,2) = %s; r(1,3) = %s; r(2,3) = %s; r(1,4) = %s; r(2,4) = %s; r(3,4) = %s",
    f2(cm[1, 2]), f2(cm[1, 3]), f2(cm[2, 3]), f2(cm[1, 4]), f2(cm[2, 4]), f2(cm[3, 4]))

# ------------------------------------------------------------------ RQ1 ------
if (!is.null(p1)) {
hdr("RQ1: Hypothetical choice (Phase 1, N = 212)")
mc <- mcnemar.test(table(p1$hyp_mastery, p1$hyp_performance), correct = TRUE)
say("Scaffolding chosen: mastery scenario %s%%, performance scenario %s%% (N = %d); McNemar chi2(1) = %s, p %s",
    pct(mean(p1$hyp_mastery)), pct(mean(p1$hyp_performance)), nrow(p1), f2(mc$statistic), pv(mc$p.value))
say("Shifted in expected direction (S under mastery, A under performance): %d; reverse: %d",
    sum(p1$hyp_mastery == 1 & p1$hyp_performance == 0), sum(p1$hyp_mastery == 0 & p1$hyp_performance == 1))
if (HAS_SENS) say("Phase 2 children (N = %d): scaffolding under mastery %s%%, under performance %s%%; expected shift %d, reverse %d (scenario-sensitive %d)",
    nrow(d), pct(mean(d$hyp_mastery)), pct(mean(d$hyp_performance)),
    sum(d$hyp_mastery == 1 & d$hyp_performance == 0), sum(d$hyp_mastery == 0 & d$hyp_performance == 1),
    sum(d$scenario_sensitive))

}

# ------------------------------------------------------------------ RQ2 ------
hdr("RQ2: Randomized framing and actual choice (Table 3)")
say("Valid trials: %d", nrow(tr))
g0 <- gee(choice ~ mastery, tr)
say("Trial-level GEE: %s", gee_or(g0, "mastery"))
g1 <- gee(choice ~ mastery + baseline_reasoning + baseline_confidence, tr)
say("Adjusted for baseline reasoning and confidence: %s", gee_or(g1, "mastery"))
say("First actual choice: %s vs %s, diff %s, %s", pct(mean(d$first_choice[M])), pct(mean(d$first_choice[P])),
    diff_ci(d$first_choice[M], d$first_choice[P]), chi(table(d$mastery, d$first_choice)))
say("Predominant actual choice: %s vs %s, diff %s, %s (uncorrected: %s)", pct(mean(d$predominant[M])), pct(mean(d$predominant[P])),
    diff_ci(d$predominant[M], d$predominant[P]), chi(table(d$mastery, d$predominant)),
    chi(table(d$mastery, d$predominant), correct = FALSE))

# ------------------------------------------------------------------ RQ3 ------
hdr("RQ3: Hypothetical choice and actual choice (Table 4)")
for (cnd in 1:0) {
  s <- d[d$mastery == cnd, ]
  tb <- table(hypothetical = s$judgment_matched, actual = s$predominant)
  say("%s (n = %d): hypothetical S -> actual S %d, actual A %d; hypothetical A -> actual S %d, actual A %d",
      ifelse(cnd == 1, "Mastery-oriented", "Performance-evaluative"), nrow(s), tb["1", "1"], tb["1", "0"], tb["0", "1"], tb["0", "0"])
  mc <- mcnemar.test(tb, correct = TRUE)
  say("  hypothetical S = %s%%, predominant actual S = %s%%; McNemar chi2(1) = %s, p %s, kappa = %s",
      pct(mean(s$judgment_matched)), pct(mean(s$predominant)), f2(mc$statistic), pv(mc$p.value),
      f3(kappa2(s$judgment_matched, s$predominant)))
  say("  hypothetical answer-provision choosers with predominant scaffolding: %d of %d (%s%%)",
      tb["0", "1"], sum(tb["0", ]), pct(tb["0", "1"] / sum(tb["0", ])))
}
lg <- glm(predominant ~ judgment_matched, family = binomial, data = d)
ci <- exp(confint.default(lg)["judgment_matched", ])
say("Overall: OR = %s, 95%% CI [%s, %s], p %s; agreement %s%% vs chance %s%%, kappa = %s",
    f2(exp(coef(lg)[2])), f2(ci[1]), f2(ci[2]), pv(summary(lg)$coefficients[2, 4]),
    pct(mean(d$judgment_matched == d$predominant)),
    pct(mean(d$judgment_matched) * mean(d$predominant) + (1 - mean(d$judgment_matched)) * (1 - mean(d$predominant))),
    f3(kappa2(d$judgment_matched, d$predominant)))
kd <- function(s) kappa2(s$judgment_matched[s$mastery == 1], s$predominant[s$mastery == 1]) -
                  kappa2(s$judgment_matched[s$mastery == 0], s$predominant[s$mastery == 0])
boots <- replicate(5000, {
  i <- c(sample(which(M), replace = TRUE), sample(which(P), replace = TRUE))
  kd(d[i, ])
})
say("Delta kappa (mastery - performance) = %s, stratified bootstrap (5,000) 95%% CI [%s, %s]",
    f3(kd(d)), f3(quantile(boots, .025)), f3(quantile(boots, .975)))

# ------------------------------------------- Exploratory: response context ----
hdr("Exploratory: Framing x Response Context (Figure 2)")
long <- rbind(data.frame(id = seq_len(nrow(d)), mastery = d$mastery, context = 0, choice = d$judgment_matched),
              data.frame(id = seq_len(nrow(d)), mastery = d$mastery, context = 1, choice = d$predominant))
long <- long[order(long$id, long$context), ]
gx <- gee(choice ~ mastery * context, long)
say("Framing x Response Context: %s", gee_or(gx, "mastery:context"))
for (ctx in 0:1) for (cnd in 1:0) {
  x <- long$choice[long$context == ctx & long$mastery == cnd]
  w <- wilson(sum(x), length(x))
  say("  context %d (0 = hypothetical, 1 = actual), mastery = %d: %s%% [Wilson 95%% CI %s, %s]", ctx, cnd, pct(mean(x)), pct(w[1]), pct(w[2]))
}

# ------------------------------------------------------------------ RQ4 ------
hdr("RQ4: Evaluations of the two systems (Table S5)")
for (it in list(c("ease_scaffold", "ease_answer"), c("smarter_scaffold", "smarter_answer"))) {
  b <- d[!is.na(d[[it[1]]]) & !is.na(d[[it[2]]]), ]
  w <- suppressWarnings(wilcox.test(b[[it[1]]], b[[it[2]]], paired = TRUE, exact = FALSE))
  say("%s vs %s: n rating both = %d, M = %s vs %s, Wilcoxon V = %s, p %s", it[1], it[2], nrow(b),
      f2(mean(b[[it[1]]])), f2(mean(b[[it[2]]])), w$statistic, pv(w$p.value))
  for (v in it) say("  all raters %s: M = %s (SD = %s, n = %d)", v, f2(mean(d[[v]], na.rm = TRUE)),
                    f2(sd(d[[v]], na.rm = TRUE)), sum(!is.na(d[[v]])))
}

# ------------------------------------------------------ SI Section S5 --------
hdr("SI S5: Actual choice patterns (Table S2)")
tp <- table(d$pattern, d$mastery)
for (r in rownames(tp)) say("  %s: %d (%s%%); mastery %d (%s%%), performance %d (%s%%)", r, sum(tp[r, ]),
                            pct(sum(tp[r, ]) / nrow(d)), tp[r, "1"], pct(tp[r, "1"] / sum(M)), tp[r, "0"], pct(tp[r, "0"] / sum(P)))
say("  %s", chi(tp, correct = FALSE))

# ------------------------------------------------------ SI Section S6 --------
if (HAS_SENS) {
hdr("SI S6.1: Phase 1 scenario sensitivity as a moderator (Table S3)")
gs <- gee(choice ~ mastery * scenario_sensitive, tr)
say("Framing x Scenario Sensitivity: %s", gee_or(gs, "mastery:scenario_sensitive"))
for (s_ in 1:0) {
  x <- d[d$scenario_sensitive == s_, ]
  say("  sensitive = %d (n = %d): %s%% vs %s%%, %s", s_, nrow(x), pct(mean(x$predominant[x$mastery == 1])),
      pct(mean(x$predominant[x$mastery == 0])), chi(table(x$mastery, x$predominant)))
}

}

hdr("SI S6.2: Task sequence and item characteristics (Table S4)")
show <- function(label, fit, term) {
  s <- summary(fit)$coefficients[term, ]
  say("  %s: b = %s, p %s", label, f3(s[["Estimate"]]), pv(s[["Pr(>|W|)"]]))
}
tr$eight <- as.numeric(tr$n_alternatives == 8)
show("Trial position (Model 1)", gee(choice ~ mastery + position, tr), "position")
show("Framing x Trial position (Model 2)", gee(choice ~ mastery * position, tr), "mastery:position")
show("Response format, 8 vs. 6 (Model 3)", gee(choice ~ mastery + eight, tr), "eight")
show("Framing x Response format (Model 4)", gee(choice ~ mastery * eight, tr), "mastery:eight")
gset <- gee(choice ~ mastery + factor(set), tr)   # Model 5: SPM set as a five-level factor
sp <- summary(gset)$coefficients; sp <- sp[grepl("^factor\\(set\\)", rownames(sp)), ]
say("  SPM set, factor (Model 5): all p >= %s", sub("^0", "", f3(min(sp[, "Pr(>|W|)"]))))
for (k in c(13, 12)) say("  First %d items: %s", k, gee_or(gee(choice ~ mastery, tr[tr$position <= k, ]), "mastery"))

say(""); say("R version: %s; geepack %s", R.version.string, as.character(packageVersion("geepack")))
close(out)
