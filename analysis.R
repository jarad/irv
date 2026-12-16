source("irv.R")

# To generate these files, run fake_data.R
d <- read.csv("test.csv")
d <- read.tcsv("testt.csv")

# Mean ranks (lower is better)
colMeans(d)

# Instant run-off voting
#  - iteratively, least first place votes gets eliminated
res <- irv(d)
res                  # round-by-round table, transfers, and result
plot(res)            # one panel per round (needs ggplot2)
as.data.frame(res)   # counts per round in long format, e.g. for write.csv()
irv_winner(res)

# Full ranking: remove the winner and re-run the count for each later place
ranking <- irv_ranking(d)
ranking
plot_ranking_pdf(ranking, "irv_ranking_test.pdf")
