# =============================================================================
# 00_prepare_data.R  —  run ONCE, locally, by the authors. Do NOT upload the
# master files or the private/ folder.
#
# Converts the authors' two master spreadsheets (which contain children's names)
# into the three de-identified files analysed by 01_analysis.R.
#
# Usage:  Rscript code/00_prepare_data.R path/to/phase1_master.xlsx path/to/phase2_master.xlsx
# Requires: readxl. Save this script as UTF-8 (it contains Chinese column names).
#
# phase1_master: one row per child assessed in Phase 1 (N = 226), with the
#                responses to both goal scenarios. It cannot be linked to Phase 2.
# phase2_master: one row per child in Phase 2 (N = 212), as in the lab's
#                212-child file, with both scenario responses and the
#                per-item choices Item1–Item15.
# Edit the column names below if your master files use different ones.
# Codes in the master files: 1 = scaffolding (启发式), 2 = answer provision
# (直接答案型); task goal 1 = mastery, 2 = performance.
# =============================================================================

suppressPackageStartupMessages(library(readxl))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2)
m1 <- as.data.frame(read_excel(args[1]))
m2 <- as.data.frame(read_excel(args[2]))
u8 <- function(x) { Encoding(x) <- "UTF-8"; x }

COLS1 <- lapply(list(
  hyp_mastery     = "掌握情境选择",   # Phase 1 mastery scenario (1/2)
  hyp_performance = "表现情境选择"    # Phase 1 performance scenario (1/2)
), u8)
COLS2 <- lapply(list(
  student_no       = "学号",           # dropped (replaced by random child_id)
  class            = "班级",
  sex              = "性别",           # 男 / 女
  reasoning        = "A版得分",         # 9-item short form, 0–9
  confidence       = "前测效能感",       # 1–4
  hyp_mastery    = "掌握情境选择",     # Phase 1 mastery scenario (1/2)
  hyp_performance= "表现情境选择",     # Phase 1 performance scenario (1/2)
  condition        = "任务目标",         # Phase 2 framing (1 = mastery, 2 = performance)
  ease_scaffold    = "任务难度1",
  ease_answer      = "任务难度2",
  smarter_scaffold = "长期影响1",
  smarter_answer   = "长期影响2"
), u8)
ITEM_COLS <- paste0("Item", 1:15)   # per-item system choice (1/2), blank if not reached
AGE_COL <- u8("年龄")               # optional: age in years
MALE <- u8("男"); FEMALE <- u8("女")

miss <- c(setdiff(unlist(COLS1), names(m1)), setdiff(c(unlist(COLS2), ITEM_COLS), names(m2)))
if (length(miss)) stop("Columns not found: ", paste(miss, collapse = ", "))

ITEMS <- data.frame(item = c("A6","A9","A12","B5","B8","B11","C5","C8","C9","D5","D6","D9","E3","E6","E8"),
                    position = 1:15)
ITEMS$set <- substr(ITEMS$item, 1, 1)
ITEMS$n_alternatives <- ifelse(ITEMS$set %in% c("A", "B"), 6, 8)
to01 <- function(x) ifelse(is.na(x), NA, ifelse(x == 1, 1, ifelse(x == 2, 0, NA)))
dir.create("data", showWarnings = FALSE); dir.create("private", showWarnings = FALSE)
set.seed(4417)

# ---- Phase 1 judgments (unlinked) ----
p1 <- data.frame(respondent_id = sprintf("R%03d", sample(nrow(m1))),
                 hyp_mastery = to01(m1[[COLS1$hyp_mastery]]),
                 hyp_performance = to01(m1[[COLS1$hyp_performance]]))
p1 <- p1[order(p1$respondent_id), ]
write.csv(p1, "data/phase1_hypothetical_choices.csv", row.names = FALSE)

# ---- Phase 2 children ----
m2$child_id <- sprintf("C%03d", sample(nrow(m2)))
m2$class_id <- paste0("K", as.integer(factor(m2[[COLS2$class]])))
write.csv(data.frame(student_no = m2[[COLS2$student_no]], class = m2[[COLS2$class]],
                     child_id = m2$child_id, class_id = m2$class_id),
          "private/id_key_DO_NOT_SHARE.csv", row.names = FALSE, fileEncoding = "UTF-8")
p2 <- data.frame(child_id = m2$child_id,
                 sex = ifelse(m2[[COLS2$sex]] == MALE, "M", ifelse(m2[[COLS2$sex]] == FEMALE, "F", NA)),
                 baseline_reasoning = m2[[COLS2$reasoning]], baseline_confidence = m2[[COLS2$confidence]],
                 hyp_mastery = to01(m2[[COLS2$hyp_mastery]]),
                 hyp_performance = to01(m2[[COLS2$hyp_performance]]),
                 mastery = ifelse(m2[[COLS2$condition]] == 1, 1, 0),
                 ease_scaffold = m2[[COLS2$ease_scaffold]], ease_answer = m2[[COLS2$ease_answer]],
                 smarter_scaffold = m2[[COLS2$smarter_scaffold]], smarter_answer = m2[[COLS2$smarter_answer]])
if (AGE_COL %in% names(m2)) p2$age_years <- round(as.numeric(m2[[AGE_COL]]), 2) else
  message("No age column found: add age in years as '年龄' to report M age from the shared data.")
p2 <- p2[order(p2$child_id), ]
write.csv(p2, "data/phase2_children.csv", row.names = FALSE)

tr <- do.call(rbind, lapply(1:15, function(k) {
  data.frame(child_id = m2$child_id, position = k, item = ITEMS$item[k], set = ITEMS$set[k],
             n_alternatives = ITEMS$n_alternatives[k], choice = to01(m2[[ITEM_COLS[k]]]))
}))
tr <- tr[!is.na(tr$choice), ]
tr <- tr[order(tr$child_id, tr$position), ]
write.csv(tr, "data/phase2_trials.csv", row.names = FALSE)

cat(sprintf("Phase 1: %d children; Phase 2: %d children (mastery %d, performance %d); %d valid trials\n",
            nrow(p1), nrow(p2), sum(p2$mastery == 1), sum(p2$mastery == 0), nrow(tr)))
cat("Expected from the manuscript: 226; 212 (107, 105); 3,169 trials\n")
