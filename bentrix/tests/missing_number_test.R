# A number that is missing - NA, NaN, an average's first values - is refused, never written null (2026-12-25): an order whose stop came out NA went out
# with none. What is no number and missing stays null, and a list's own numbers are held to the same.
#
#   Rscript sdk/r/bentrix/tests/missing_number_test.R   (from the repository's root)
#
# Mutation: the refusal taken out of .bx_scalar_json - red, the stop is written null.
here <- dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))
# From the source tree (Rscript) the files are sourced; under R CMD check (no --file) the installed package's own functions, internals included, are used.
files <- list.files(file.path(here, "..", "R"), full.names = TRUE)
if (length(files)) for (f in files) source(f) else { ns <- asNamespace("bentrix"); for (n in ls(ns, all.names = TRUE)) assign(n, get(n, envir = ns), envir = globalenv()) }
said <- function(x) tryCatch(.bx_json(.bx_plain(x)), error = function(e) paste("refused:", conditionMessage(e)))
bad <- c(said(list(volume = 0.1, sl = NA_real_)), said(list(sl = NaN)), said(list(legs = list(list(sl = Inf)))), said(list(x = c(1, NA))), said(list(n = NA_integer_)))
good <- said(list(volume = 0.1, tag = NA, n = 3L, on = TRUE, sl = NULL))
ok <- all(startsWith(bad, "refused:")) && identical(good, "{\"volume\":0.1,\"tag\":null,\"n\":3,\"on\":true}")
cat(if (ok) "ok\n" else paste0("FAIL: ", paste(c(bad, good), collapse = " | "), "\n"))
quit(status = if (ok) 0 else 1)
