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

# For each vote: find the winner by instant runoff, then remove the winner(s)
# from every ballot and run it again on the remaining candidates to decide
# the next place, until every candidate is ranked.
results <- list()
for (sheet in sheets) {
  cat("\n==========", sheet, "==========\n\n")
  d <- read_ballots(file, sheet = sheet)
  results[[sheet]] <- irv_ranking(d)
  print(results[[sheet]])
}

# One PDF per vote, named after the tab (e.g. irv_President.pdf): the final
# ranking on page 1, then a page for each place showing every round of its
# count with a written explanation of each step (needs ggplot2).
for (sheet in sheets) {
  safe <- gsub("^_+|_+$", "", gsub("[^A-Za-z0-9_-]+", "_", sheet))
  pdf_file <- paste0("irv_", safe, ".pdf")
  plot_ranking_pdf(results[[sheet]], pdf_file, main = sheet)
  cat("Saved", pdf_file, "\n")
}

# Final ranking of each vote
for (sheet in sheets) {
  cat("\n", sheet, "\n", sep = "")
  print(as.data.frame(results[[sheet]])[, c("place", "candidate", "tied")],
        row.names = FALSE)
}
