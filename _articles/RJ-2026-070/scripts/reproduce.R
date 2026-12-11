# Run from the extracted submission directory: Rscript scripts/reproduce.R
# Install the CRAN rqti version described in REPRODUCTION.md first.
stopifnot(as.character(utils::packageVersion("rqti")) == "1.4.0")
dir.create("output/analysis", recursive = TRUE, showWarnings = FALSE)
source("RQTI-package.R", echo = TRUE)

# Replicate the results used in Section 4.5 from the bundled rqti example data.
answered <- tasks_df[tasks_df$is_answer_given, ]
result_summary <- data.frame(
  task_rows = nrow(tasks_df), item_rows = nrow(items_df),
  answered_tasks = nrow(answered),
  mean_duration_minutes = mean(answered$duration) / 60,
  mean_relative_score = mean(answered$score_candidate / answered$score_max)
)
stopifnot(result_summary$task_rows == 200L,
          result_summary$item_rows == 500L,
          result_summary$answered_tasks == 159L,
          abs(result_summary$mean_duration_minutes - 5.9831237) < 1e-6,
          abs(result_summary$mean_relative_score - 0.4790356) < 1e-6)
print(result_summary)
write.csv(result_summary, "output/analysis/result-summary.csv", row.names = FALSE)

writeLines(capture.output(sessionInfo()), "output/analysis/session-info.txt")
