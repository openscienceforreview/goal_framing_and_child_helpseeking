# Codebook

Missing values are blank (`NA`). AI systems are always coded **1 = scaffolding AI, 0 = answer-provision AI**.

## data/phase2_children.csv — one row per Phase 2 child (N = 212)

| Variable | Description | Values |
|---|---|---|
| `child_id` | Random child identifier (same in the trials file) | C001–C212 |
| `sex` | Child sex | F, M |
| `baseline_reasoning` | Nine-item short form of Raven's SPM (Bilker et al., 2012), number correct | 0–9 |
| `baseline_confidence` | Baseline task confidence, single pictorial item | 1 (low) – 4 (very high) |
| `hyp_mastery` | Hypothetical choice under the mastery-oriented scenario (Phase 1) | 1, 0 |
| `hyp_performance` | Hypothetical choice under the performance-evaluative scenario (Phase 1) | 1, 0 |
| `mastery` | Goal framing in Phase 2 | 1 = mastery-oriented, 0 = performance-evaluative |
| `ease_scaffold` | "Did Xiaofei make the task easier?" — scaffolding AI | 1–4 (four-face pictorial scale, higher = more positive); blank if not rated |
| `ease_answer` | Same item — answer-provision AI | 1–4; blank if not rated |
| `smarter_scaffold` | "Do you think a child who uses Xiaofei from an early age would become smarter?" — scaffolding AI | 1–4 (four-face pictorial scale, higher = more positive); blank if not rated |
| `smarter_answer` | Same item — answer-provision AI | 1–4; blank if not rated |

Children generally rated only the system(s) they had used.

## data/phase2_trials.csv — one row per recorded AI selection (3,169 rows)

| Variable | Description | Values |
|---|---|---|
| `child_id` | Random child identifier | |
| `position` | Position of the item in the task | 1–15 |
| `item` | Raven's SPM item | A6 … E8 |
| `set` | SPM set | A–E |
| `n_alternatives` | Number of response alternatives | 6 (sets A, B), 8 (sets C–E) |
| `choice` | Actual choice of AI on this item | 1, 0 |

Five children did not reach the final items within the 15-minute limit; the 11 items they did not reach have no row.

Derived in `01_analysis.R` (not stored): **first actual choice** (system on the first recorded item), **predominant actual choice** (system selected on more than half of a child's recorded items), **actual choice pattern** (scaffolding on all items / answer provision on all items / switched at least once), **hypothetical choice matched to the assigned framing** (`hyp_mastery` for mastery-oriented children, `hyp_performance` for performance-evaluative children), and **Phase 1 scenario sensitivity** (1 if `hyp_mastery` ≠ `hyp_performance`).
