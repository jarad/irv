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
