# This computer is dialled past a proxy named in the environment (2026-12-24): the pairing's secret and the token never reach one.
# The proxy named here is a port nothing listens on, so a request handed to it fails; Bentrix's stand-in is a static answer over base R's sockets.
#
#   Rscript sdk/r/bentrix/tests/direct_test.R   (from the repository's root)
#
# Mutation: the noproxy option removed - red, the request fails at the proxy.
here <- dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))
# From the source tree (Rscript) the files are sourced; under R CMD check (no --file) the installed package's own functions, internals included, are used.
files <- list.files(file.path(here, "..", "R"), full.names = TRUE)
if (length(files)) for (f in files) source(f) else { ns <- asNamespace("bentrix"); for (n in ls(ns, all.names = TRUE)) assign(n, get(n, envir = ns), envir = globalenv()) }
Sys.unsetenv(c("no_proxy", "NO_PROXY"))
Sys.setenv(http_proxy = "http://127.0.0.1:9", all_proxy = "http://127.0.0.1:9")
port <- 20000L + as.integer(Sys.getpid() %% 20000L)
serve <- sprintf("s <- serverSocket(%dL); c <- socketAccept(s, blocking = TRUE, open = 'r+b', timeout = 20); n <- 0L; repeat { l <- readLines(c, 1L); if (grepl('^content-length:', l, ignore.case = TRUE)) n <- as.integer(sub('.*: *', '', l)); if (!nzchar(l)) break }; if (n) readBin(c, 'raw', n); b <- '{\"token\":\"abc\"}'; writeLines(c('HTTP/1.1 200 OK', 'Content-Type: application/json', paste0('Content-Length: ', nchar(b)), 'Connection: close', ''), c, sep = '\\r\\n'); writeLines(b, c, sep = ''); close(c); close(s)", port)
file <- tempfile(fileext = ".R")
writeLines(serve, file)
system2(file.path(R.home("bin"), "Rscript"), file, wait = FALSE)
Sys.sleep(1.5)
out <- tryCatch(.bx_post(sprintf("http://127.0.0.1:%d/mcp/pair", port), "{}", list("Content-Type" = "application/json"), 10), error = function(e) list(status = conditionMessage(e), text = ""))
ok <- identical(as.integer(out$status), 200L) && grepl("abc", out$text)
cat(if (ok) "ok\n" else paste0("FAIL: ", out$status, "\n"))
quit(status = if (ok) 0 else 1)
