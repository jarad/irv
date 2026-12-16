
# Re-number each ballot's ranks so that the remaining candidates are ranked
# 1, 2, 3, ... (unranked candidates stay NA).
rerank <- function(d) {
  for (v in seq_len(nrow(d))) {
    d[v, ] <- as.numeric(as.factor(as.numeric(d[v, ])))
  }
  return(d)
}

# From https://stackoverflow.com/questions/17288197/reading-a-csv-file-organized-horizontally
read.tcsv = function(file, header=TRUE, sep=",", ...) {

  n = max(count.fields(file, sep=sep), na.rm=TRUE)
  x = readLines(file)

  .splitvar = function(x, sep, n) {
    var = unlist(strsplit(x, split=sep))
    length(var) = n
    return(var)
  }

  x = do.call(cbind, lapply(x, .splitvar, sep=sep, n=n))
  x = apply(x, 1, paste, collapse=sep)
  out = read.table(text=x, sep=sep, header=header, ...)
  return(out)

}


#' Run an instant-runoff vote.
#'
#' @param d A data frame or matrix with one row per ballot and one column per
#'   candidate. Each entry is the rank that voter gave the candidate
#'   (1 = first choice). NA means the candidate was not ranked.
#' @param .round,.force Internal: used when exploring tie branches.
#'
#' @return An object of class "irv". Printing it shows a round-by-round table;
#'   `plot()` draws a chart of each round; `as.data.frame()` gives the counts
#'   in long format; `irv_winner()` gives the winner(s).
#'
#' Each round, every ballot counts for its highest-ranked remaining candidate.
#' A candidate with more than half of the active (non-exhausted) ballots wins.
#' Otherwise the candidate with the fewest votes is eliminated. If several
#' candidates tie for fewest, every possible elimination is tried and the
#' results are reported as separate branches.
irv <- function(d, .round = 1, .force = NULL) {
  d <- as.matrix(d)
  if (is.null(colnames(d))) colnames(d) <- paste0("Candidate", seq_len(ncol(d)))
  if (is.null(.force) && .round == 1) d <- clean_ballots(d)
  storage.mode(d) <- "numeric"
  d <- rerank(d)

  n_ballots <- nrow(d)
  rounds    <- list()
  winner    <- NULL   # set if a candidate gets a majority
  tied      <- NULL   # set if all remaining candidates are tied
  branches  <- NULL   # set if there is a tie for last place
  r         <- .round

  repeat {
    counts    <- colSums(d == 1, na.rm = TRUE)
    active    <- sum(counts)
    rnd <- list(round      = r,
                counts     = counts,
                active     = active,
                exhausted  = n_ballots - active,
                majority   = floor(active / 2) + 1,
                eliminated = NULL,
                transfers  = NULL,
                tie        = NULL)

    if (is.null(.force)) {
      if (active > 0 && any(counts > active / 2)) {
        winner <- names(counts)[counts > active / 2]
        rounds[[length(rounds) + 1]] <- rnd
        break
      }

      low <- names(counts)[counts == min(counts)]

      if (length(low) == length(counts)) {
        tied <- low
        rounds[[length(rounds) + 1]] <- rnd
        break
      }

      if (length(low) > 1) {
        # Tie for last: try eliminating each tied candidate in turn.
        rnd$tie <- low
        rounds[[length(rounds) + 1]] <- rnd
        branches <- lapply(low, function(cand) irv(d, .round = r, .force = cand))
        names(branches) <- low
        break
      }
      elim <- low
    } else {
      elim   <- .force
      .force <- NULL
    }

    # Eliminate and record where that candidate's ballots go next
    from <- which(!is.na(d[, elim]) & d[, elim] == 1)
    d    <- rerank(d[, colnames(d) != elim, drop = FALSE])
    next_choice <- vapply(from, function(v) {
      j <- which(d[v, ] == 1)
      if (length(j)) colnames(d)[j] else "Exhausted"
    }, character(1))

    rnd$eliminated <- elim
    rnd$transfers  <- table(factor(next_choice,
                                   levels = c(colnames(d), "Exhausted")))
    rounds[[length(rounds) + 1]] <- rnd
    r <- r + 1
  }

  structure(list(n_ballots = n_ballots,
                 rounds    = rounds,
                 winner    = winner,
                 tied      = tied,
                 branches  = branches),
            class = "irv")
}


#' The possible winner(s) of an irv result.
#'
#' Returns a single name when the result is decisive (including when every way
#' of breaking a tie for last gives the same winner), otherwise all candidates
#' who could win depending on how ties are broken.
irv_winner <- function(x) {
  if (!is.null(x$winner)) return(x$winner)
  if (!is.null(x$tied))   return(x$tied)
  sort(unique(unlist(lapply(x$branches, irv_winner))))
}


#' Long-format table of the vote count in each round.
as.data.frame.irv <- function(x, ...) {
  n <- length(x$rounds)
  out <- do.call(rbind, lapply(seq_len(n), function(k) {
    rnd <- x$rounds[[k]]
    status <- rep("continuing", length(rnd$counts))
    status[names(rnd$counts) %in% rnd$eliminated] <- "eliminated"
    status[names(rnd$counts) %in% rnd$tie]        <- "tied for last"
    if (k == n) {
      status[names(rnd$counts) %in% x$winner] <- "winner"
      status[names(rnd$counts) %in% x$tied]   <- "tied"
    }
    data.frame(round     = rnd$round,
               candidate = names(rnd$counts),
               votes     = as.integer(rnd$counts),
               percent   = if (rnd$active > 0) 100 * rnd$counts / rnd$active else NA_real_,
               status    = status,
               row.names = NULL,
               stringsAsFactors = FALSE)
  }))
  out
}


# Candidates ordered by how far they got, then by votes in their last round.
.irv_order <- function(x) {
  df <- as.data.frame(x)
  last <- df[!duplicated(df$candidate, fromLast = TRUE), ]
  last$candidate[order(-last$round, -last$votes)]
}

.fmt_pct <- function(p) ifelse(is.na(p), "", sprintf("%.1f%%", p))


print.irv <- function(x, indent = "", header = TRUE, ...) {
  rounds <- x$rounds
  cands  <- .irv_order(x)
  p <- function(...) cat(indent, ..., "\n", sep = "")

  if (header) {
    p("Instant runoff vote: ", x$n_ballots, " ballots, ",
      length(rounds[[1]]$counts), " candidates")
    p("")
  }

  # Round-by-round table: "votes (percent of active ballots)"
  tab <- sapply(rounds, function(rnd) {
    v <- rnd$counts[cands]
    cell <- ifelse(is.na(v), "",
                   sprintf("%d (%s)", v,
                           .fmt_pct(if (rnd$active > 0) 100 * v / rnd$active else NA)))
    c(cell,
      as.character(rnd$exhausted),
      as.character(rnd$majority))
  })
  tab <- matrix(tab, ncol = length(rounds))
  marks <- ifelse(cands %in% x$winner, "  <- winner",
                  ifelse(cands %in% x$tied, "  <- tied", ""))
  rownames(tab) <- c(cands, "Exhausted", "Needed to win")
  colnames(tab) <- paste("Round", sapply(rounds, `[[`, "round"))

  w_row <- max(nchar(rownames(tab)))
  w_col <- pmax(nchar(colnames(tab)), apply(nchar(tab), 2, max))
  line  <- function(lab, cells, mark = "")
    p(formatC(lab, width = -w_row), "  ",
      paste(sprintf("%*s", w_col, cells), collapse = "  "), mark)
  line("", colnames(tab))
  for (i in seq_along(cands)) line(cands[i], tab[i, ], marks[i])
  p(strrep("-", w_row + sum(w_col) + 2 * length(w_col)))
  line("Exhausted",     tab[length(cands) + 1, ])
  line("Needed to win", tab[length(cands) + 2, ])
  p("")

  # What happened each round
  for (rnd in rounds) {
    if (!is.null(rnd$eliminated)) {
      tr <- rnd$transfers[rnd$transfers > 0]
      moves <- if (length(tr)) paste0(names(tr), " +", tr, collapse = ", ") else "none"
      p("Round ", rnd$round, ": ", rnd$eliminated, " eliminated (",
        rnd$counts[rnd$eliminated], " votes). Transfers: ", moves)
    }
  }

  last <- rounds[[length(rounds)]]
  if (!is.null(x$winner)) {
    p("Round ", last$round, ": ", x$winner, " wins with ", last$counts[x$winner],
      " of ", last$active, " active votes (",
      .fmt_pct(100 * last$counts[x$winner] / last$active), ").")
  } else if (!is.null(x$tied)) {
    p("Round ", last$round, ": all remaining candidates are tied (",
      paste(x$tied, collapse = ", "), ").")
  } else {
    p("Round ", last$round, ": tie for last place between ",
      paste(last$tie, collapse = ", "), " (", min(last$counts),
      " votes each). Trying each elimination:")
    for (b in names(x$branches)) {
      p("")
      p("  === If ", b, " is eliminated ===")
      print(x$branches[[b]], indent = paste0(indent, "  "), header = FALSE)
    }
  }

  if (header) {
    w <- irv_winner(x)
    p("")
    if (length(w) == 1) {
      p("RESULT: ", w, " wins",
        if (!is.null(x$branches)) " (regardless of how ties are broken)" else "", ".")
    } else {
      p("RESULT: undecided. Depending on how ties are broken, the winner could be: ",
        paste(w, collapse = ", "), ".")
    }
  }
  invisible(x)
}


#' Plot an irv result: one panel per round, one bar per remaining candidate.
#'
#' The dashed line shows the number of votes needed to win that round.
#' For results with tie branches, use `branch` to choose which branch to
#' follow, e.g. plot(res, branch = "optionC"). `main` adds a label to the
#' start of the title, e.g. plot(res, main = "Vote 1").
plot.irv <- function(x, branch = NULL, main = NULL, ...) {
  if (!requireNamespace("ggplot2", quietly = TRUE))
    stop("plot.irv() needs the ggplot2 package.")

  # Follow a tie branch, if requested, and stitch its rounds onto this path
  path <- x
  while (!is.null(path$branches)) {
    b <- if (length(branch)) branch[1] else names(path$branches)[1]
    if (!b %in% names(path$branches))
      stop("Branch '", b, "' not found. Options: ",
           paste(names(path$branches), collapse = ", "))
    if (!length(branch))
      message("Tie for last place; plotting the branch where ", b,
              " is eliminated. Use `branch =` to choose another.")
    branch <- branch[-1]
    sub <- path$branches[[b]]
    path <- list(n_ballots = x$n_ballots,
                 rounds    = c(path$rounds[-length(path$rounds)], sub$rounds),
                 winner    = sub$winner, tied = sub$tied, branches = sub$branches)
    class(path) <- "irv"
  }

  df <- as.data.frame(path)
  df$candidate <- factor(df$candidate, levels = rev(.irv_order(path)))
  df$status <- factor(df$status, levels = c("winner", "tied", "continuing",
                                            "tied for last", "eliminated"))
  df$label <- paste0(df$votes, " (", .fmt_pct(df$percent), ")")
  df$panel <- factor(paste("Round", df$round), levels = paste("Round", unique(df$round)))

  thr <- data.frame(panel    = factor(paste("Round", sapply(path$rounds, `[[`, "round")),
                                      levels = levels(df$panel)),
                    majority = sapply(path$rounds, `[[`, "majority"))

  colors <- c("winner"        = "#257de0",
              "tied"          = "#6a4ce2",
              "continuing"    = "#b3b3b3",
              "tied for last" = "#f2a600",
              "eliminated"    = "#f47230")

  w <- irv_winner(path)
  ttl <- if (!is.null(path$winner)) paste(path$winner, "wins") else
    paste("Tie between", paste(w, collapse = ", "))
  if (!is.null(main)) ttl <- paste0(main, ": ", ttl)

  xmax <- max(df$votes, thr$majority) * 1.45

  ggplot2::ggplot(df, ggplot2::aes(x = votes, y = candidate)) +
    ggplot2::geom_col(ggplot2::aes(fill = status), width = 0.7) +
    ggplot2::geom_vline(data = thr, ggplot2::aes(xintercept = majority),
                        linetype = "dashed", colour = "#666666") +
    ggplot2::geom_text(ggplot2::aes(label = label), hjust = -0.1, size = 3.2,
                       colour = "#191919") +
    ggplot2::facet_wrap(~ panel, nrow = 1) +
    ggplot2::scale_fill_manual(values = colors, drop = TRUE, name = NULL) +
    ggplot2::scale_x_continuous(limits = c(0, xmax), expand = c(0, 0)) +
    ggplot2::labs(title = ttl,
                  subtitle = paste0(x$n_ballots,
                                    " ballots. Dashed line = votes needed to win that round."),
                  x = "First-choice votes", y = NULL) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(),
                   panel.grid.minor   = ggplot2::element_blank(),
                   legend.position    = "bottom",
                   strip.text         = ggplot2::element_text(face = "bold"),
                   plot.title         = ggplot2::element_text(face = "bold"))
}


#' Clean a ballot matrix before counting.
#'
#' Blank, non-numeric, zero or negative ranks become NA (unranked). If a voter
#' gives the same rank to more than one candidate, the ballot is counted only
#' up to the rank before the duplicate (the duplicate and everything after it
#' become NA). Ballots with no ranks at all are dropped. Each fix is reported
#' with a warning that lists the affected rows.
clean_ballots <- function(d) {
  d <- as.data.frame(d, check.names = FALSE, stringsAsFactors = FALSE)
  cands <- names(d)
  if (is.null(cands) || any(cands == ""))
    stop("Every column must be named with a candidate.")

  d[] <- lapply(d, function(x) trimws(as.character(x)))
  bad <- !is.na(d) & d != "" & is.na(suppressWarnings(as.matrix(sapply(d, as.numeric))))
  m <- suppressWarnings(matrix(as.numeric(as.matrix(d)), nrow = nrow(d),
                               dimnames = list(NULL, cands)))
  if (any(bad))
    warning("Non-numeric ranks treated as blank in rows: ",
            paste(unique(which(bad, arr.ind = TRUE)[, 1]), collapse = ", "),
            call. = FALSE)
  if (any(m <= 0, na.rm = TRUE)) {
    warning("Ranks of zero or below treated as blank in rows: ",
            paste(unique(which(m <= 0, arr.ind = TRUE)[, 1]), collapse = ", "),
            call. = FALSE)
    m[m <= 0] <- NA
  }

  # Same rank given to more than one candidate
  dup_rows <- c()
  for (v in seq_len(nrow(m))) {
    r <- m[v, ]
    dups <- unique(r[!is.na(r) & duplicated(r)])
    if (length(dups)) {
      m[v, !is.na(r) & r >= min(dups)] <- NA
      dup_rows <- c(dup_rows, v)
    }
  }
  if (length(dup_rows))
    warning("Duplicate ranks: ballots counted only up to the duplicated rank in rows: ",
            paste(dup_rows, collapse = ", "), call. = FALSE)

  empty <- rowSums(!is.na(m)) == 0
  if (any(empty)) {
    warning(sum(empty), " ballot(s) with no valid ranks dropped (rows: ",
            paste(which(empty), collapse = ", "), ").", call. = FALSE)
    m <- m[!empty, , drop = FALSE]
  }
  m
}


#' Read ballots from a CSV or Excel file.
#'
#' The expected layout is one row per voter and one column per candidate, with
#' the candidate names as the header and the voter's rank in each cell
#' (1 = most preferred; blank = not ranked):
#'
#'   Alice,Bob,Carol
#'   1,2,3
#'   2,1,
#'
#' @param file Path to a .csv, .xlsx or .xls file.
#' @param sheet For Excel files: the sheet (tab) to read, by name or number.
#'   Defaults to the first sheet. Use readxl::excel_sheets(file) to list them.
#' @param candidates Optional: which columns are candidates (names or
#'   positions). By default, every column with at least one numeric value is
#'   used, so columns like timestamps or names are dropped automatically. Give
#'   this if the file has other numeric columns, such as a voter ID.
#' @param skip Rows to skip after the header row (e.g. survey exports that put
#'   extra description rows under the header).
#' @param strip Optional text to remove from the column names, e.g. a question
#'   prefix like "Rank the candidates - ".
#' @return A numeric matrix ready for irv().
read_ballots <- function(file, sheet = 1, candidates = NULL, skip = 0,
                         strip = NULL) {
  if (grepl("\\.xlsx?$", file, ignore.case = TRUE)) {
    if (!requireNamespace("readxl", quietly = TRUE))
      stop("Reading Excel files needs the readxl package: install.packages(\"readxl\")")
    d <- as.data.frame(readxl::read_excel(file, sheet = sheet,
                                          .name_repair = "minimal"),
                       check.names = FALSE, stringsAsFactors = FALSE)
    # Date/time columns (e.g. form timestamps) are not candidates
    is_date <- vapply(d, function(x) inherits(x, c("POSIXt", "Date")), logical(1))
    if (is.null(candidates) && any(is_date)) {
      message("Ignoring date columns: ", paste(names(d)[is_date], collapse = ", "))
      d <- d[, !is_date, drop = FALSE]
    }
    d[] <- lapply(d, as.character)
    if (skip > 0) d <- d[-seq_len(min(skip, nrow(d))), , drop = FALSE]
    # Drop rows that are completely empty in the spreadsheet
    d <- d[rowSums(!is.na(d) & d != "") > 0, , drop = FALSE]
  } else {
    header <- names(read.csv(file, nrows = 1, check.names = FALSE,
                             colClasses = "character"))
    d <- read.csv(file, header = FALSE, skip = 1 + skip, check.names = FALSE,
                  colClasses = "character", na.strings = c("", "NA"),
                  col.names = header)
  }
  if (!is.null(strip)) names(d) <- gsub(strip, "", names(d), fixed = TRUE)
  names(d) <- trimws(names(d))

  if (is.null(candidates)) {
    has_number <- vapply(d, function(x)
      any(!is.na(suppressWarnings(as.numeric(x)))), logical(1))
    if (any(!has_number))
      message("Ignoring non-numeric columns: ",
              paste(names(d)[!has_number], collapse = ", "))
    d <- d[, has_number, drop = FALSE]
  } else {
    if (is.character(candidates) && !all(candidates %in% names(d)))
      stop("Columns not found: ",
           paste(setdiff(candidates, names(d)), collapse = ", "),
           "\nAvailable columns: ", paste(names(d), collapse = ", "))
    d <- d[, candidates, drop = FALSE]
  }
  if (ncol(d) < 2) stop("Need at least two candidate columns.")
  message("Candidates: ", paste(names(d), collapse = ", "))

  clean_ballots(d)
}
