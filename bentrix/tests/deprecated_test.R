# The R client's own names: every export is `bx_`-prefixed, and the bare names it had stay for one MINOR as forwarders that warn (.Deprecated) and answer what the new
# name answers; a table answer takes `as = "list"` for the shape it had before the data frames; a client and a workbench print as what they are.
#
#   Rscript sdk/r/bentrix/tests/deprecated_test.R
#
# Mutations, each seen red: `agents_dir` not warning; `connect` forwarding to `bx_pair`; `as = "list"` answering a data frame; the workbench's print method removed.
here <- dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))
.bx_use <- function(...) {
  files <- file.path(here, "..", "R", c(...))
  if (all(file.exists(files))) for (f in files) source(f)
  else { ns <- asNamespace("bentrix"); for (n in ls(ns, all.names = TRUE)) assign(n, get(n, envir = ns), envir = globalenv()) }
}
.bx_use("generated.R", "client.R", "records.R", "bench.R")
failed <- 0L
check <- function(c, what) if (!isTRUE(c)) { cat("FAIL:", what, "\n"); failed <<- failed + 1L }

# What an expression warned, and what it answered (an error is an answer: its condition).
seen <- function(expr) {
  warned <- NULL
  value <- withCallingHandlers(tryCatch(expr, error = function(e) e), warning = function(w) { warned <<- w; invokeRestart("muffleWarning") })
  list(value = value, warning = warned)
}
deprecated <- function(w, new) inherits(w, "deprecatedWarning") && grepl(new, conditionMessage(w), fixed = TRUE)

# The old function names: each warns, naming its successor, and answers what the successor answers.
w <- seen(agents_dir())
check(deprecated(w$warning, "bx_agents_dir") && identical(w$value, bx_agents_dir()), "agents_dir")
w <- seen(default_name())
check(deprecated(w$warning, "bx_default_name") && identical(w$value, bx_default_name()), "default_name")
folder <- tempfile("bx-agents-")
dir.create(folder)
w <- seen(current_agents_dir(folder))
check(deprecated(w$warning, "bx_current_agents_dir") && identical(w$value, bx_current_agents_dir(folder)), "current_agents_dir")
w <- seen(bentrix_client("http://127.0.0.1:1/mcp", "t"))
check(deprecated(w$warning, "bx_client") && inherits(w$value, "bentrix_client") && identical(w$value$url, "http://127.0.0.1:1/mcp"), "bentrix_client")
# connect and pair reach the network or a folder: with no application the answer is the same refusal as the new name's, after the same warning.
w <- seen(connect("t", folder))
check(deprecated(w$warning, "bx_connect") && inherits(w$value, "bentrix_not_running") && inherits(seen(bx_connect("t", folder))$value, "bentrix_not_running"), "connect")
w <- seen(pair("http://127.0.0.1:1", "s", "t"))
check(deprecated(w$warning, "bx_pair") && inherits(w$value, "error"), "pair")

# The constants stay, and are the new ones.
check(identical(CATALOGUE_VERSION, bx_catalogue_version) && identical(CATALOGUE_DIGEST, bx_catalogue_digest) && grepl("^[0-9]+\\.[0-9]+\\.[0-9]+$", bx_catalogue_version), "the catalogue constants")

# A table answer takes `as`: a data frame by default, the list of rows the engine wrote with "list".
uri <- "bentrix://lab/wb/1"
resources <- list()
resources[[uri]] <- list(engine = "ok", markets = list(list(symbol = "XAUUSD")))
resources[[paste0(uri, "/book")]] <- list(positions = list(list(ticket = 7, side = "buy", volume = 0.1)), orders = list(list(ticket = 8, kind = "buy_limit", volume = 0.2)))
resources[[paste0(uri, "/deals")]] <- list(items = list(list(ticket = 3, side = "buy", entry = "in")))
client <- list(call = function(name, args = list()) {
  if (identical(name, "resource_read")) return(resources[[args$uri]])
  if (identical(name, "bars_get")) return(list(bars = list(list(1, 2, 3, 1, 2.5, 9), list(2, 2.5, 3, 2, 2.8, 4)), last_forming = TRUE))
  stop("the client was asked for ", name)
})
b <- .bx_bench_of(client, uri, "walk")
check(is.data.frame(b$positions()) && is.data.frame(b$positions(as = "data.frame")), "positions: a data frame")
as_list <- b$positions(as = "list")
check(!is.data.frame(as_list) && is.list(as_list) && length(as_list) == 1L && identical(as_list[[1]]$ticket, 7), "positions as a list: the rows the engine wrote")
check(!is.data.frame(b$orders(as = "list")) && !is.data.frame(b$deals(as = "list")), "orders and deals as lists")
bars <- b$bars(interval = "M1", limit = 2L, as = "list")
check(!is.data.frame(bars) && length(bars) == 1L && identical(bars[[1]][[5]], 2.5), "bars as a list: the closed rows")
check(inherits(seen(b$positions(as = "tibble"))$value, "bentrix_error"), "an unknown shape is refused in words")

# A client and a workbench print as what they are.
check(inherits(b, "bentrix_bench") && grepl("^<bentrix workbench \"walk\" bentrix://lab/wb/1>$", capture.output(print(b))), "the workbench prints")
shown <- capture.output(print(bx_client("http://127.0.0.1:1/mcp", "t")))
check(grepl("^<bentrix client http://127.0.0.1:1/mcp, catalogue [0-9.]+>$", shown), "the client prints")

cat(if (failed == 0L) "ok\n" else paste(failed, "failed\n"))
if (failed > 0L) quit(status = 1L)
