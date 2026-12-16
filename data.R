source("irv.R")

# Ballot file: one row per voter, one column per candidate. The header row
# has the candidate names and each cell is that voter's rank for the
# candidate (1 = most preferred, blank = not ranked). For example:
#
#   Alice,Bob,Carol
#   1,2,3
#   2,1,
#   3,1,2
#
# Other columns that aren't numbers (timestamps, names, emails) are ignored.
# Options for other layouts:
#   candidates = c("Alice", "Bob", "Carol")  # use only these columns
#   skip = 2                                 # extra rows under the header
#   strip = "Rank the candidates - "         # remove text from column names
file <- "vote.csv"

d <- read_ballots(file)

res <- irv(d)
res         # round-by-round table and result
plot(res)   # one panel per round (needs ggplot2)
