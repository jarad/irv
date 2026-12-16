# irv
Instant runoff voting

## Usage

```r
source("irv.R")
d <- read.csv("test.csv")   # one row per ballot, one column per candidate, 1 = first choice
res <- irv(d)
res          # round-by-round table
plot(res)    # bar chart of each round (needs ggplot2)
```

Printing the result shows a table like this:

```
Instant runoff vote: 35 ballots, 4 candidates

                  Round 1     Round 2
optionB        17 (48.6%)  18 (51.4%)  <- winner
optionA        10 (28.6%)  11 (31.4%)
optionC         6 (17.1%)   6 (17.1%)
optionD          2 (5.7%)            
-------------------------------------
Exhausted               0           0
Needed to win          18          18

Round 1: optionD eliminated (2 votes). Transfers: optionA +1, optionB +1
Round 2: optionB wins with 18 of 35 active votes (51.4%).

RESULT: optionB wins.
```

* Blank (`NA`) ranks are allowed. A ballot with no remaining ranked candidates
  is *exhausted*, and a majority is more than half of the ballots still active.
* If there is a tie for last place, every possible elimination is tried and
  each branch is shown. The result says whether the winner depends on how the
  tie is broken. `plot(res, branch = "optionC")` picks which branch to plot.
* `as.data.frame(res)` gives the counts in long format; `irv_winner(res)`
  returns the winner(s).
