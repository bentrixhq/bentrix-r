# A signed-in Bentrix is found with no argument (F-1, 2026-12-03): the pointer at the well-known folder names the account's folder;
# current_agents_dir follows it only while its process lives and the folder holds an endpoint file.
#
#   Rscript sdk/r/bentrix/tests/discovery_test.R
#
# Mutation: current_agents_dir returning its argument -> the second check red.
here <- dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))
# From the source tree (Rscript) the files are sourced; under R CMD check (no --file) the installed package's own functions, internals included, are used.
.bx_use <- function(...) {
  files <- file.path(here, "..", "R", c(...))
  if (all(file.exists(files))) for (f in files) source(f)
  else { ns <- asNamespace("bentrix"); for (n in ls(ns, all.names = TRUE)) assign(n, get(n, envir = ns), envir = globalenv()) }
}
.bx_use("client.R")
failed <- 0L
check <- function(c, what) if (!isTRUE(c)) { cat("FAIL:", what, "\n"); failed <<- failed + 1L }

d <- tempfile("bx-r-disc-")
well_known <- file.path(d, "BENTRIX", "agents")
account <- file.path(d, "BENTRIX", "workspace", "accounts", "c2474b6b928b71f5", "agents")
dir.create(well_known, recursive = TRUE); dir.create(account, recursive = TRUE)
pointer <- file.path(well_known, "agents-folder.json")
writeLines(jsonlite::toJSON(list(folder = account, pid = Sys.getpid()), auto_unbox = TRUE), pointer)
check(identical(bx_current_agents_dir(well_known), well_known), "the folder holds no endpoint file")
writeLines("{}", file.path(account, "endpoint.json"))
check(identical(bx_current_agents_dir(well_known), account), "the pointer was not followed")
writeLines("not json", pointer)
check(identical(bx_current_agents_dir(well_known), well_known), "a pointer that does not read")
unlink(pointer)
check(identical(bx_current_agents_dir(well_known), well_known), "no pointer")
cat(if (failed == 0L) "ok\n" else paste(failed, "failed\n"))
quit(status = if (failed == 0L) 0L else 1L)
