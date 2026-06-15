library(tidyverse)
library(patchwork)


theme_ns <- theme(text = element_text(family = "Helvetica"),
                  plot.title = element_text(size = 16, face = "bold.italic", hjust = 0, margin = margin(0, 0, 6, 0)),
                  plot.subtitle = element_text(size = 14, face = "plain", hjust = 0, margin = margin(0, 0, 2, 0)),
                  axis.title = element_text(size = 12, face = "bold", margin = margin(4,4,4,4)),
                  axis.title.x.bottom = element_text(face = "bold", margin = margin(4,0,0,0)),
                  axis.title.y.left = element_text(face = "bold", margin = margin(0,4,0,0)),
                  legend.title = element_text(face = "bold", size = 10, hjust = 0.5),
                  legend.title.position = "top", 
                  legend.direction = "horizontal",
                  axis.line = element_line(),
                  axis.ticks = element_blank(),
                  panel.grid = element_blank(), 
                  panel.background = element_blank(),
                  plot.background = element_blank(),
                  legend.background = element_blank(),
                  legend.box.background = element_blank(),
                  strip.text = element_text(size = 12, face = "bold", margin = margin(0,0,2,0)),
                  strip.background = element_blank())
theme_set(theme_ns)

data <- readxl::read_xlsx("AnalyticsAgentValidationSummary.xlsx")

gpt_data <- 
    data |> 
        filter(MODEL %in% c("GPT-5.4", "User")) 

# 1. Prepare Data
plot_data <- data |>
  filter(MODEL %in% c("GPT-5.4", "User") & MODE == "One-Shot") |>
  pivot_wider(
    id_cols = TASK_SUMMARY,
    names_from = MODEL,
    values_from = c(INPUT_TIME, TOTAL_TIME, TOTAL_EDITS, RESULT_QUALITY_COMPARISON, TOTAL_EDIT_SEVERITY)
  ) |>
  rename(
    GPT_Input = `INPUT_TIME_GPT-5.4`,
    User_Input = INPUT_TIME_User,
    GPT_Time = `TOTAL_TIME_GPT-5.4`,
    User_Time = TOTAL_TIME_User,
    Edits = `TOTAL_EDITS_GPT-5.4`,
    Severity = `TOTAL_EDIT_SEVERITY_GPT-5.4`,
    Agreement = `RESULT_QUALITY_COMPARISON_GPT-5.4`
  ) |>
  mutate(
    time_diff = User_Time - GPT_Time,
    Severity_label = factor(Severity, levels = seq(0, 3), labels = c("None", "Minor", "Moderate", "Major")), 
    Agreement_label = factor(Agreement, levels = seq(-3, 3), labels = c("User >>> Model", "User >> Model", "User > Model", "User = Model", "Model > User", "Model >> User", "Model >>> User"))
  ) |>
  mutate(TASK_SUMMARY_WRAP = str_wrap(TASK_SUMMARY, width = 60)) |>
  mutate(TASK_SUMMARY_WRAP = fct_reorder(TASK_SUMMARY_WRAP, time_diff))

plot_data |> 
  summarise(
    sum_user = sum(User_Time),
    sum_GPT = sum(GPT_Time), 
    sum_diff = sum(time_diff))

# 2. Main Dumbbell Plot
one_shot_timing_summary <- ggplot(plot_data) +
  geom_segment(aes(x = GPT_Time, xend = User_Time, y = TASK_SUMMARY_WRAP, yend = TASK_SUMMARY_WRAP),
               color = "#b2b2b2", linewidth = 1.5, alpha = 0.5) +
  geom_point(aes(x = GPT_Time, y = TASK_SUMMARY_WRAP), color = scico::scico(1, palette = "vik", begin = 0.9, end = 0.9), size = 4) +
  geom_point(aes(x = User_Time, y = TASK_SUMMARY_WRAP), color = scico::scico(1, palette = "vik", begin = 0.1, end = 0.1), size = 4) +
  geom_label(aes(x = 540, y = TASK_SUMMARY_WRAP, label = Agreement_label, fill = Agreement), hjust = 0, label.size = 0, size = 3.5, show.legend = F, alpha = 0.5) +
  annotate("text", label = "Result Quality", x = 540, y = 12.75, hjust = 0, fontface = "bold") + 
  scico::scale_fill_scico(palette = "vik", begin = 0.1, end = 0.9, midpoint = 0) + 
  scale_x_continuous(breaks = seq(0, 480, by = 60)) +
  coord_cartesian(clip = "off") + 
  labs(title = "Task Completion Time", subtitle = "Expert User vs. GPT-5.4", x = "Min", y = NULL) +
  theme(axis.line.y.left = element_blank(), axis.text.y.left = element_text(face = "bold", color = "black"), panel.grid.major.x = element_line(colour = scales::alpha("grey50", 0.1)), plot.margin = margin(t = 10, r = 80, b = 10, l = 10))
ggsave("figures/one_shot_experiment_summary.jpg", one_shot_timing_summary, bg = "white", width = 8, height = 5, dpi = 600)
ggsave("figures/one_shot_experiment_summary.svg", one_shot_timing_summary, bg = "white", width = 8, height = 5, dpi = 600)


one_shot_input_timing_summary <- ggplot(plot_data) +
  geom_segment(aes(x = GPT_Input, xend = User_Input, y = TASK_SUMMARY_WRAP, yend = TASK_SUMMARY_WRAP),
               color = "#b2b2b2", linewidth = 1.5, alpha = 0.5) +
  geom_point(aes(x = GPT_Input, y = TASK_SUMMARY_WRAP), 
             color = scico::scico(1, palette = "vik", begin = 0.9, end = 0.9), size = 4) +
  geom_point(aes(x = User_Input, y = TASK_SUMMARY_WRAP), 
             color = scico::scico(1, palette = "vik", begin = 0.1, end = 0.1), size = 4) +
  geom_label(aes(x = 540, y = TASK_SUMMARY_WRAP, label = Agreement_label, fill = Agreement), 
             hjust = 0, label.size = 0, size = 3.5, show.legend = F, alpha = 0.5) +
  annotate("text", label = "Result Quality", x = 540, y = 12.75, hjust = 0, fontface = "bold") + 
  scico::scale_fill_scico(palette = "vik", begin = 0.1, end = 0.9, midpoint = 0) + 
  scale_x_continuous(breaks = seq(0, 480, by = 60)) +
  coord_cartesian(clip = "off") + 
  labs(title = "User Input Time Comparison", 
       subtitle = "Expert User vs. GPT-5.4", 
       x = "Min", y = NULL) +
  theme(axis.line.y.left = element_blank(), 
        axis.text.y.left = element_text(face = "bold", color = "black"), 
        panel.grid.major.x = element_line(colour = scales::alpha("grey50", 0.1)), 
        plot.margin = margin(t = 10, r = 80, b = 10, l = 10))
ggsave("figures/one_shot_input_timing_summary.jpg", one_shot_input_timing_summary, bg = "white", width = 8, height = 5, dpi = 600)
ggsave("figures/one_shot_input_timing_summary.svg", one_shot_input_timing_summary, bg = "white", width = 8, height = 5, dpi = 600)


### Evaluate SQL Reports
sql_report_analysis <- read_delim("results/agent_query_equivalence_results.csv")

sql_report_analysis <- 
  sql_report_analysis |> 
    mutate(
      ID = factor(row_number()),
      Task_Summary = fct_reorder(Task_Summary, Score)
    )

# 1. Core Data Plot
p1 <- ggplot(sql_report_analysis, aes(x = Score, y = Task_Summary, fill = Classification)) +
  geom_col(alpha = 0.5) +
  geom_point() +
  scale_fill_manual(values = c("white", scico::scico(1, palette = "vik", begin = 0.9, end = 0.9), scico::scico(1, palette = "vik", begin = 0.1, end = 0.1))) + 
  scale_x_continuous(limits = c(-3, 3), breaks = c(-2.5, 0, 2.5), labels = c("Prefer Human", "Equivalent", "Prefer Agent")) + 
  labs(title = "SQL Comparison") + 
  theme(
    legend.position = "none",
    axis.title.y.left = element_blank(),
    axis.text.y = element_text(size = 6, hjust = 1, color = "black", face = "bold"),
    axis.line.y.left = element_blank(),
    panel.grid.minor = element_blank(),
    plot.title.position = "plot", 
    plot.title = element_text(size = 11, hjust = 0.4, face = "bold", margin = margin(b = 10))
  )

# 2. Error Type Text Column with Square Tiles
p2 <- ggplot(sql_report_analysis, aes(y = Task_Summary)) +
  geom_tile(aes(x = 0, fill = Error_Type), width = 0.8, height = 0.9, alpha = 0.25) +
  geom_text(aes(x = 0, label = case_when(
    str_detect(Error_Type, "Prompt") ~ "Ambiguity",
    str_detect(Error_Type, "Logic") ~ "Logic Error",
    TRUE ~ NA
  )), size = 2, fontface = "bold", color = "black") +
  scale_x_continuous(limits = c(-0.5, 0.5)) +
  scale_fill_manual(
    values = c(
      "Prompt ambiguity" = "magenta4", 
      "Logic error" = "palegreen4"
    ),
    na.value = "white"
  ) +
  theme_void() +
  labs(title = "Error Type") +
  theme(
    legend.position = "none",
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    plot.title.position = "plot",
    plot.title = element_text(size = 11, face = "bold", hjust = 0.5, margin = margin(b = 10)) 
  )

# 4. Stitch them together using patchwork
# & theme(...) applies a universal alignment hook to all subplots safely
final_plot <- p1 + p2 + plot_layout(widths = c(3, 0.6)) & 
  theme(plot.margin = margin(t = 10, r = 5, b = 10, l = 5))

# Save the perfectly aligned output
ggsave("figures/sql_reports_analysis_viz.jpg", bg = "white", plot = final_plot, width = 8, height = 4)
ggsave("figures/sql_reports_analysis_viz.svg", bg = "white", plot = final_plot, width = 8, height = 4)



# ==============================================================================
# HYPOTHESIS TESTS
# ==============================================================================
# All tests are non-parametric (Wilcoxon signed-rank or binomial) given small
# sample sizes. Effect sizes are matched-pairs rank-biserial correlations
# (Kerby 2014): r_rb = (R+ - R-) / (R+ + R-), where R+ = sum of positive
# ranks (= W from wilcox.test) and R- = n_eff*(n_eff+1)/2 - W.
# Interpretive benchmarks: |r_rb| >= 0.1 small, 0.3 medium, 0.5 large.
# Multiple-comparison correction applied via Benjamini-Hochberg FDR across
# all primary tests at the end of this section.

rank_biserial <- function(W, n_eff) {
  denom <- n_eff * (n_eff + 1) / 2
  (2 * W - denom) / denom
}

# ── Prepare paired datasets ────────────────────────────────────────────────────
gpt_os <- data |> filter(MODE == "One-Shot", MODEL == "GPT-5.4")  |> arrange(TASK_ID)
usr_os <- data |> filter(MODE == "One-Shot", MODEL == "User")     |> arrange(TASK_ID)
qwn_os <- data |> filter(MODE == "One-Shot", MODEL == "Qwen 3.5 122B") |> arrange(TASK_ID)

# Overlapping tasks shared by GPT-5.4, Qwen 3.5 122B, and User
overlap_ids  <- intersect(gpt_os$TASK_ID, qwn_os$TASK_ID)
gpt_ov <- gpt_os |> filter(TASK_ID %in% overlap_ids)
qwn_ov <- qwn_os |> filter(TASK_ID %in% overlap_ids)
usr_ov <- usr_os |> filter(TASK_ID %in% overlap_ids)

int_agt <- data |> filter(MODE == "Interactive", MODEL != "User") |> arrange(TASK_ID)
int_usr <- data |> filter(MODE == "Interactive", MODEL == "User") |> arrange(TASK_ID)

n_os  <- nrow(gpt_os)    # 12
n_ov  <- nrow(gpt_ov)    # 9
n_int <- nrow(int_agt)   # 6

# ── 1. One-Shot total completion time: GPT-5.4 vs. Expert User ────────────────
# H1: Users take longer to complete tasks than GPT-5.4 (one-tailed)
t1 <- wilcox.test(usr_os$TOTAL_TIME, gpt_os$TOTAL_TIME,
                  paired = TRUE, alternative = "greater", conf.int = TRUE)

cat("\n=== 1. One-Shot Total Time: GPT-5.4 vs. Expert User (n =", n_os, ") ===\n")
cat("Paired Wilcoxon signed-rank; H1: User > GPT\n")
print(t1)
cat(sprintf("  r_rb = %.3f\n", rank_biserial(t1$statistic, n_os)))
cat(sprintf("  Median GPT: %.0f min | User: %.0f min | Savings: %.0f min (%.0f%%)\n",
    median(gpt_os$TOTAL_TIME), median(usr_os$TOTAL_TIME),
    median(usr_os$TOTAL_TIME - gpt_os$TOTAL_TIME),
    100 * median((usr_os$TOTAL_TIME - gpt_os$TOTAL_TIME) / usr_os$TOTAL_TIME)))

# ── 2. One-Shot user input time: GPT-5.4 vs. Expert User ──────────────────────
# H1: Users spend more time formulating their approach than writing a prompt
t2 <- wilcox.test(usr_os$INPUT_TIME, gpt_os$INPUT_TIME,
                  paired = TRUE, alternative = "greater", conf.int = TRUE)

cat("\n=== 2. One-Shot User Input Time: GPT-5.4 vs. Expert User (n =", n_os, ") ===\n")
cat("Paired Wilcoxon signed-rank; H1: User > GPT\n")
print(t2)
cat(sprintf("  r_rb = %.3f\n", rank_biserial(t2$statistic, n_os)))
cat(sprintf("  Median GPT: %.0f min | User: %.0f min\n",
    median(gpt_os$INPUT_TIME), median(usr_os$INPUT_TIME)))

# ── 3. One-Shot result quality: GPT-5.4 vs. equivalence ──────────────────────
# H0: median RESULT_QUALITY_COMPARISON = 0 (model results equivalent to user)
# Negative scores favour the user; positive scores favour the model.
q_gpt <- gpt_os$RESULT_QUALITY_COMPARISON
t3 <- wilcox.test(q_gpt, mu = 0, alternative = "two.sided", conf.int = TRUE)

# Effective n excludes zero differences (standard for signed-rank against mu=0)
n_eff_t3 <- sum(q_gpt != 0)

cat("\n=== 3. One-Shot Result Quality: GPT-5.4 vs. Equivalence (n =", n_os, ") ===\n")
cat("One-sample Wilcoxon signed-rank; H0: median = 0 (equivalent to expert)\n")
print(t3)
cat(sprintf("  r_rb = %.3f (n_eff = %d, excluding %d ties at 0)\n",
    rank_biserial(t3$statistic, n_eff_t3), n_eff_t3, sum(q_gpt == 0)))
cat(sprintf("  Tasks: model > user = %d | equivalent = %d | model < user = %d\n",
    sum(q_gpt > 0), sum(q_gpt == 0), sum(q_gpt < 0)))
cat(sprintf("  Median RESULT_QUALITY_COMPARISON = %.1f (range %d to %d)\n",
    median(q_gpt), min(q_gpt), max(q_gpt)))

# Sign test (binomial exact): ignores ties; tests whether model is more likely
# to outperform than underperform (H0: p = 0.5)
q_notie <- q_gpt[q_gpt != 0]
t3b <- binom.test(sum(q_notie > 0), length(q_notie), p = 0.5)
cat(sprintf("\n  Sign test (n = %d, excluding %d ties):\n", length(q_notie), sum(q_gpt == 0)))
print(t3b)

# ── 4. One-Shot edit burden: GPT-5.4 ──────────────────────────────────────────
# Frequency of edits required to GPT-5.4 output and their severity
edits    <- gpt_os$TOTAL_EDITS
severity <- gpt_os$TOTAL_EDIT_SEVERITY

cat("\n=== 4. One-Shot Edit Burden: GPT-5.4 (n =", n_os, ") ===\n")
cat(sprintf("  Zero-edit tasks: %d / %d (%.0f%%)\n",
    sum(edits == 0), n_os, 100 * mean(edits == 0)))
cat(sprintf("  Median edits: %.1f (IQR %.1f – %.1f)\n",
    median(edits), quantile(edits, 0.25), quantile(edits, 0.75)))
cat("  Edit severity (0 = None, 1 = Minor, 2 = Moderate, 3 = Major):\n")
print(table(factor(severity, levels = 0:3, labels = c("None", "Minor", "Moderate", "Major"))))

# Binomial exact test: H0: P(zero edits) = 0.5
t4 <- binom.test(sum(edits == 0), n_os, p = 0.5)
cat("\n  Binomial test, H0: P(zero edits) = 0.5:\n")
print(t4)

# ── 5. One-Shot total time: GPT-5.4 vs. Qwen 3.5 122B ────────────────────────
# Tasks where both models were evaluated (n = 9); H0: no difference in time
t5 <- wilcox.test(gpt_ov$TOTAL_TIME, qwn_ov$TOTAL_TIME,
                  paired = TRUE, alternative = "two.sided", conf.int = TRUE)

cat("\n=== 5. One-Shot Total Time: GPT-5.4 vs. Qwen 3.5 122B (n =", n_ov, ") ===\n")
cat("Paired Wilcoxon signed-rank; H0: no difference\n")
print(t5)
n_eff_t5 <- sum(gpt_ov$TOTAL_TIME != qwn_ov$TOTAL_TIME)
cat(sprintf("  r_rb = %.3f (n_eff = %d)\n", rank_biserial(t5$statistic, n_eff_t5), n_eff_t5))
cat(sprintf("  Median GPT: %.0f min | Qwen: %.0f min\n",
    median(gpt_ov$TOTAL_TIME), median(qwn_ov$TOTAL_TIME)))

# ── 6. One-Shot result quality: GPT-5.4 vs. Qwen 3.5 122B ────────────────────
q_diff <- gpt_ov$RESULT_QUALITY_COMPARISON - qwn_ov$RESULT_QUALITY_COMPARISON
t6 <- wilcox.test(gpt_ov$RESULT_QUALITY_COMPARISON, qwn_ov$RESULT_QUALITY_COMPARISON,
                  paired = TRUE, alternative = "two.sided", conf.int = TRUE)

cat("\n=== 6. One-Shot Result Quality: GPT-5.4 vs. Qwen 3.5 122B (n =", n_ov, ") ===\n")
cat("Paired Wilcoxon signed-rank on RESULT_QUALITY_COMPARISON; H0: no difference\n")
print(t6)
n_eff_t6 <- sum(q_diff != 0)
cat(sprintf("  r_rb = %.3f (n_eff = %d, excluding %d ties)\n",
    rank_biserial(t6$statistic, n_eff_t6), n_eff_t6, sum(q_diff == 0)))
cat(sprintf("  Median GPT quality: %.1f | Qwen quality: %.1f\n",
    median(gpt_ov$RESULT_QUALITY_COMPARISON), median(qwn_ov$RESULT_QUALITY_COMPARISON)))
cat(sprintf("  Tasks where GPT > Qwen: %d | equal: %d | GPT < Qwen: %d\n",
    sum(q_diff > 0), sum(q_diff == 0), sum(q_diff < 0)))

# ── 7. Interactive total time: Agents vs. Expert User ─────────────────────────
# GPT-5.4 (tasks 13, 14, 17) and Qwen 3.5 122B (tasks 15, 16, 18) pooled.
# H1: Users take longer in interactive mode as well (one-tailed)
t7 <- wilcox.test(int_usr$TOTAL_TIME, int_agt$TOTAL_TIME,
                  paired = TRUE, alternative = "greater", conf.int = TRUE)

cat("\n=== 7. Interactive Total Time: Agents vs. Expert User (n =", n_int, ") ===\n")
cat("Paired Wilcoxon; GPT-5.4 (tasks 13,14,17) + Qwen (tasks 15,16,18) pooled; H1: User > Agent\n")
print(t7)
cat(sprintf("  r_rb = %.3f\n", rank_biserial(t7$statistic, n_int)))
cat(sprintf("  Median Agent: %.0f min | User: %.0f min | Savings: %.0f%%\n",
    median(int_agt$TOTAL_TIME), median(int_usr$TOTAL_TIME),
    100 * median((int_usr$TOTAL_TIME - int_agt$TOTAL_TIME) / int_usr$TOTAL_TIME)))

# ── 8. Interactive result quality: descriptive summary ────────────────────────
# Only n_eff = 2 non-zero RESULT_QUALITY_COMPARISON values after excluding ties;
# a formal significance test is uninformative at this sample size.
int_quality <- int_agt$RESULT_QUALITY_COMPARISON

cat("\n=== 8. Interactive Result Quality: Agents vs. Equivalence (n =", n_int, ") ===\n")
cat("Formal test omitted: only", sum(int_quality != 0, na.rm = TRUE),
    "non-zero observations after excluding ties (underpowered).\n")
cat(sprintf("  Tasks: model > user = %d | equivalent = %d | model < user = %d\n",
    sum(int_quality > 0, na.rm = TRUE),
    sum(int_quality == 0, na.rm = TRUE),
    sum(int_quality < 0, na.rm = TRUE)))

# ── 9. SQL query equivalence: classification proportion ───────────────────────
# H1: P(Equivalent or Prefer Agent) > 0.5 — agent SQL is at least as good as
# the human-written query in the majority of cases
n_sql   <- nrow(sql_report_analysis)
n_equiv <- sum(sql_report_analysis$Classification %in% c("Equivalent", "Prefer Agent"))
t9 <- binom.test(n_equiv, n_sql, p = 0.5, alternative = "greater")

cat("\n=== 9. SQL Query Classification: P(Equivalent or Prefer Agent) (n =", n_sql, ") ===\n")
cat(sprintf("  Equivalent or better: %d / %d (%.0f%%)\n",
    n_equiv, n_sql, 100 * n_equiv / n_sql))
print(table(sql_report_analysis$Classification))
print(t9)

# ── 10. SQL query score distribution ──────────────────────────────────────────
# H0: median score = 0 (agent and human queries are equivalent on average).
# Score > 0 favours the agent; score < 0 favours the human.
t10 <- wilcox.test(sql_report_analysis$Score, mu = 0,
                   alternative = "two.sided", conf.int = TRUE)
n_eff_t10 <- sum(sql_report_analysis$Score != 0)

cat("\n=== 10. SQL Query Score Distribution (n =", n_sql, ") ===\n")
cat("One-sample Wilcoxon signed-rank; H0: median score = 0\n")
print(t10)
cat(sprintf("  r_rb = %.3f (n_eff = %d, excluding %d zero scores)\n",
    rank_biserial(t10$statistic, n_eff_t10), n_eff_t10, sum(sql_report_analysis$Score == 0)))
cat(sprintf("  Median score: %.2f (IQR %.2f – %.2f)\n",
    median(sql_report_analysis$Score),
    quantile(sql_report_analysis$Score, 0.25),
    quantile(sql_report_analysis$Score, 0.75)))

# ── Multiple testing correction (Benjamini-Hochberg FDR) ──────────────────────
primary_pvals <- c(
  "1_one_shot_total_time"       = t1$p.value,
  "2_one_shot_input_time"       = t2$p.value,
  "3_one_shot_quality_wilcoxon" = t3$p.value,
  "3b_one_shot_quality_sign"    = t3b$p.value,
  "4_zero_edit_proportion"      = t4$p.value,
  "5_gpt_vs_qwen_time"          = t5$p.value,
  "6_gpt_vs_qwen_quality"       = t6$p.value,
  "7_interactive_time"          = t7$p.value,
  "9_sql_classification"        = t9$p.value,
  "10_sql_score"                = t10$p.value
)

fdr_adj <- p.adjust(primary_pvals, method = "BH")

hyp_table <- data.frame(
  Test              = names(primary_pvals),
  p_value           = round(primary_pvals, 4),
  p_adj_BH          = round(fdr_adj, 4),
  sig_0.05          = ifelse(fdr_adj < 0.05, "*", ""),
  row.names         = NULL
)

cat("\n=== Multiple Testing Correction: Benjamini-Hochberg FDR ===\n")
print(hyp_table, row.names = FALSE)

write.csv(hyp_table, "results/hypothesis_test_summary.csv", row.names = FALSE)
cat("\nHypothesis test summary saved to results/hypothesis_test_summary.csv\n")

