# irv
Instant runoff voting

## Installation

The packages this code needs (ggplot2 for plots and PDFs, readxl for Excel
files) are listed in `DESCRIPTION`. To install them, run this from the project
folder:

```r
install.packages("remotes")   # if you don't have it
remotes::install_deps()
```

Or install them directly: `install.packages(c("ggplot2", "readxl"))`.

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

## Full ranking

`irv_ranking(d)` ranks every candidate. The instant runoff winner takes 1st
place. The winner is then removed from every ballot and the count is run again
on the remaining candidates to decide 2nd place, and so on. Candidates who tie
share a place, and the next place is skipped (1st, 1st, 3rd). The last
remaining candidate takes last place without a count.

```r
ranking <- irv_ranking(d)
ranking                                     # final ranking, then every count
plot_ranking_pdf(ranking, "ranking.pdf")    # PDF report
as.data.frame(ranking)                      # ranking as a table
```

The PDF starts with the final ranking and how each place was decided. Each
place then gets a page with one panel per round of its count and a written
account of every round: who was eliminated and where their ballots went. If a
count has a tie for last place, each way of breaking it gets its own page.

## Reading your own ballots

`data.R` reads `vote.xlsx`, an Excel workbook with one vote per tab, and runs
the count for every tab. In each tab: one row per voter, candidate names in the
header, and each cell holding that voter's rank (1 = most preferred, blank =
not ranked). For each tab it prints the full ranking and every count, writes
the ranking report to a PDF named after the tab (e.g. `irv_President.pdf`),
and ends with a summary of each vote's ranking. Reading Excel needs the readxl package.

```r
d <- read_ballots("vote.xlsx", sheet = "President")   # one tab
d <- read_ballots("vote.csv")                         # CSV works too
```

Columns that aren't numbers (timestamps, emails) are ignored. Options for other
layouts: `candidates =` picks the columns to use, `skip =` skips extra rows
under the header, and `strip =` removes text from column names. Bad ranks are
cleaned with a warning that names the rows. Non-numeric values count as blank.
A ballot that gives the same rank to two candidates is counted only up to the
rank before the duplicate. Empty ballots are dropped. `vote.xlsx`, `vote.csv`
and the `irv_*.pdf` plots are gitignored so real ballots and results aren't
committed by accident.
