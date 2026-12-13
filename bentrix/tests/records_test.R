# The workbench's records and enumerated words (the Bench table's, generated into R/records.R): a list of records is a data frame whose columns are the
# record's fields in order and of their types - and are there when there is no row -, one record is a named list of the same, a value the engine did not
# answer is NA, a word is the text the engine wrote, a position stands in for its ticket by one row, and a bench's members answer them, through a client
# that is a function.
#
#   Rscript sdk/r/bentrix/tests/records_test.R
#
# Mutations, each seen red: an absent number read as 0 (the NA checks); a candle row's volume read from the close's index (the candles); "sell" read as "buy"
# (the words).
here <- dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))
# From the source tree (Rscript) the files are sourced; under R CMD check (no --file) the installed package's own functions, internals included, are used.
.bx_use <- function(...) {
  files <- file.path(here, "..", "R", c(...))
  if (all(file.exists(files))) for (f in files) source(f)
  else { ns <- asNamespace("bentrix"); for (n in ls(ns, all.names = TRUE)) assign(n, get(n, envir = ns), envir = globalenv()) }
}
.bx_use("client.R", "records.R", "bench.R")
failed <- 0L
check <- function(c, what) if (!isTRUE(c)) { cat("FAIL:", what, "\n"); failed <<- failed + 1L }

# The words.
check(identical(bx_words$Side, c("buy", "sell")) && "awaiting_person" %in% bx_words$Outcome && identical(bx_words$DealEntry, c("in", "out", "in_out", "out_by")), "the words")

# A list of records is a data frame of the record's columns, one row each.
positions <- list(
  list(ticket = 7, symbol = "XAUUSD", side = "sell", volume = 0.1, price_open = 2300.5, sl = 2310, tp = 0, opened_ms = 1.7e12, from_a_later_bentrix = "ignored"),
  list(ticket = 8, symbol = "XAUUSD", side = "buy", volume = 0.2, tag = "a")
)
df <- .bx_rec_frame(positions, "Position")
check(is.data.frame(df) && nrow(df) == 2L && identical(names(df), names(.bx_rec_spec$Position)), "a data frame of the record's columns")
check(identical(df$side, c("sell", "buy")) && identical(df$ticket, c(7, 8)) && df$opened_ms[1] == 1.7e12, "the values")
check(is.character(df$symbol) && is.numeric(df$volume) && is.numeric(df$ticket) && is.character(df$tag), "the types")
check(identical(df$tag, c(NA_character_, "a")), "an absent optional text is NA")
check(is.na(df$price_open[2]) && is.na(df$sl[2]) && df$sl[1] == 2310, "an absent number is NA, never 0")
check(!("from_a_later_bentrix" %in% names(df)), "a key this version does not know is left out")

# With no row the columns are still there, and of their types.
none <- .bx_rec_frame(list(), "Position")
check(is.data.frame(none) && nrow(none) == 0L && identical(names(none), names(.bx_rec_spec$Position)) && is.numeric(none$ticket) && is.character(none$side), "no row, the same columns")
check(nrow(.bx_rec_frame(NULL, "Deal")) == 0L, "no list is no row")

# A logical is not a number; a word this version does not know is the text it is.
check(is.na(.bx_rec_one(list(volume = TRUE), "Position")$volume), "a logical is not a number")
check(identical(.bx_rec_frame(list(list(side = "hold")), "Position")$side, "hold"), "a word from a later version is read as the text it is")

# One record: a named list of the same fields, and none is NULL.
q <- .bx_rec_one(list(symbol = "XAUUSD", bid = 2300, ask = 2300.4, digits = 2), "Quote")
check(identical(names(q), names(.bx_rec_spec$Quote)) && is.na(q$at_ms) && q$digits == 2, "a quote before the first tick has no moment")
check(is.null(.bx_rec_one_or_null(NULL, "Quote")), "no quote is NULL")

# The rows of bars_get.
candles <- .bx_rec_frame_rows(list(list(1.7e12, 2300, 2305, 2298, 2303, 120), list(1.7e12 + 6e4, 2303, 2306)), "Candle")
check(identical(names(candles), c("time", "open", "high", "low", "close", "volume")) && nrow(candles) == 2L, "the candles' columns")
check(candles$volume[1] == 120 && candles$close[1] == 2303 && candles$high[1] == 2305 && is.na(candles$low[2]) && is.na(candles$volume[2]), "a row's fields in order; a short row leaves NA")
check(nrow(.bx_rec_frame_rows(list(), "Candle")) == 0L, "no rows")

# A position stands in for its ticket by one row.
check(.bx_ticket(df[1, ]) == 7 && .bx_ticket(7) == 7 && .bx_ticket(list(ticket = 9)) == 9, "a row stands in for its ticket")
refused <- tryCatch(.bx_ticket(df), error = function(e) conditionMessage(e))
check(is.character(refused) && grepl("one row", refused), "two rows are not a ticket")

# A bench's members answer records, through a client that is a function.
uri <- "bentrix://lab/wb/1"
resources <- list()
resources[[uri]] <- list(engine = "ok", markets = list(list(symbol = "XAUUSD")))
resources[[paste0(uri, "/book")]] <- list(
  positions = list(list(ticket = 7, side = "buy", volume = 0.1)),
  orders = list(list(ticket = 8, kind = "buy_limit", volume = 0.2))
)
resources[[paste0(uri, "/account")]] <- list(balance = 10000, equity = 10010, free_margin = 9000)
resources[[paste0(uri, "/quotes")]] <- list(items = list(list(symbol = "XAUUSD", bid = 1, ask = 2, digits = 2)))
resources[[paste0(uri, "/deals")]] <- list(items = list(list(ticket = 3, side = "buy", entry = "in")))
resources[[paste0(uri, "/events")]] <- list(items = list(list(seq = 1, type = "order", time_ms = 5)))
client <- list(call = function(name, args = list()) {
  if (identical(name, "resource_read")) return(resources[[args$uri]])
  if (identical(name, "bars_get")) return(list(bars = list(list(1, 2, 3, 1, 2.5, 9), list(2, 2.5, 3, 2, 2.8, 4)), last_forming = TRUE))
  stop("the client was asked for ", name)
})
b <- .bx_bench_of(client, uri)
ps <- b$positions()
check(is.data.frame(ps) && ps$side == "buy" && ps$ticket == 7, "positions are a data frame")
check(is.data.frame(b$orders()) && b$orders()$kind == "buy_limit", "orders are a data frame")
acct <- b$account()
check(is.list(acct) && !is.data.frame(acct) && acct$equity == 10010 && is.na(acct$margin_level_pct), "the account is a named list")
check(b$quote()$ask == 2, "the quote is a named list")
check(is.data.frame(b$deals()) && b$deals()$entry == "in" && b$events()$type == "order", "the streams are data frames")
closed <- b$bars(interval = "M1", limit = 2L)
check(is.data.frame(closed) && nrow(closed) == 1L && closed$close == 2.5 && closed$volume == 9, "the closed candles are a data frame (the forming one is not among them)")

cat(if (failed == 0L) "ok\n" else paste(failed, "failed\n"))
if (failed > 0L) quit(status = 1L)
