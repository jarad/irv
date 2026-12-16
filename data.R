source("irv.R")
library("readxl")
options(warn = 1)  # show data warnings under the vote they belong to

# Excel workbook with one vote per tab. In each tab: one row per voter, one
# column per candidate. The header row has the candidate names and each cell
# is that voter's rank for the candidate (1 = most preferred, blank = not
# ranked). For example:
#
#   Alice | Bob | Carol
#   1     | 2   | 3
#   2     | 1   |
#   3     | 1   | 2
#
# Columns that aren't numbers (timestamps, names, emails) are ignored.
# Options for other layouts, passed to read_ballots():
#   candidates = c("Alice", "Bob", "Carol")  # use only these columns
#   skip = 2                                 # extra rows under the header
#   strip = "Rank the candidates - "         # remove text from column names
# A CSV file also works: read_ballots("vote.csv").
file <- "vote.xlsx"

sheets <- excel_sheets(file)

results <- list()
for (sheet in sheets) {
  cat("\n==========", sheet, "==========\n\n")
  d <- read_ballots(file, sheet = sheet)
  results[[sheet]] <- irv(d)
  print(results[[sheet]])
}

# Plots: one per vote, each saved to its own PDF named after the tab,
# e.g. irv_President.pdf (needs ggplot2)
for (sheet in sheets) {
  p <- plot(results[[sheet]], main = sheet)
  print(p)
  safe <- gsub("^_+|_+$", "", gsub("[^A-Za-z0-9_-]+", "_", sheet))
  pdf_file <- paste0("irv_", safe, ".pdf")
  n_rounds <- length(unique(p$data$round))
  ggplot2::ggsave(pdf_file, p, width = max(6, 2.5 * n_rounds + 1), height = 4.5)
  cat("Saved", pdf_file, "\n")
}

# Winner of each vote
sapply(results, function(r) paste(irv_winner(r), collapse = " / "))
