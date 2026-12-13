# A key is the bearer and pairs with nothing: with an endpoint file and NO local.secret, bx_connect presents the key (agent_key, or BENTRIX_AGENT_KEY) as the token.
# There is no server at the endpoint, so a connect that tried to pair would fail.
#
#   R CMD INSTALL --library=<lib> sdk/r/bentrix
#   R_LIBS=<lib> Rscript sdk/r/keytest.R
#
# Mutation: bx_connect pairing though it holds a key -> the first check red (local.secret is missing).
library(bentrix)

check <- function(held, what) if (!isTRUE(held)) {
  message("FAILED: ", what)
  quit(status = 1)
}

d <- tempfile("bx-r-key-")
dir.create(d)
writeLines(sprintf('{"url":"http://127.0.0.1:1/mcp","pid":%d}', Sys.getpid()), file.path(d, "endpoint.json"))
key <- paste0("bxk_7_", strrep("A", 43))
Sys.unsetenv("BENTRIX_AGENT_KEY")
c1 <- bx_connect("k", agents_folder = d, agent_key = key)
check(inherits(c1, "bentrix_client") && identical(c1$url, "http://127.0.0.1:1/mcp"), "an explicit key did not connect")
Sys.setenv(BENTRIX_AGENT_KEY = "bxk_env")
c2 <- bx_connect("k", agents_folder = d)
check(inherits(c2, "bentrix_client"), "the environment's key did not connect")
Sys.setenv(BENTRIX_AGENT_KEY = "   ")
threw <- inherits(try(bx_connect("k", agents_folder = d), silent = TRUE), "try-error")
check(threw, "a blank key paired (it should have asked for the missing local.secret)")
# A key for another computer goes to the engine library's link and never becomes a bearer: with the library's door stood in for, bx_connect makes the client to the door.
opened <- character()
assignInNamespace(".bx_link_open", function(key) {
  opened <<- c(opened, key)
  list(url = "http://127.0.0.1:9/mcp", token = "door-token")
}, ns = "bentrix")
rk <- paste0("bxr_", strrep("A", 135))
Sys.setenv(BENTRIX_AGENT_KEY = "")
r1 <- bx_connect("k", agents_folder = file.path(d, "nowhere"), agent_key = paste0("  ", rk))
check(identical(r1$url, "http://127.0.0.1:9/mcp"), "a key for another computer was not carried by the link")
Sys.setenv(BENTRIX_AGENT_KEY = rk)
r2 <- bx_connect("k", agents_folder = file.path(d, "nowhere"))
check(identical(r2$url, "http://127.0.0.1:9/mcp"), "the environment's key for another computer was not carried by the link")
check(identical(opened, c(rk, rk)), "the key did not reach the link whole")
cat("ok\n")
