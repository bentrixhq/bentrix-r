# Bentrix SDK for R

The R client of [Bentrix](https://bentrix.net) — charts, a replay laboratory and trading through your own MetaTrader — for a program or an agent.

It finds the Bentrix running on this computer through the agents folder Bentrix writes at every start, pairs with it under the name you give — the name you see in ☰ › Settings › **Agents**, where the pairing's permissions are set — and calls every tool of Bentrix's capability catalogue over MCP. Nothing is typed: no address, no key.

The client is generated from the catalogue of the Bentrix release it came with, and checks when it connects that the running Bentrix serves the same major version.

## What you need

R 4 or later with the packages `curl` and `jsonlite`, and Bentrix open on the same computer. Installed from source the package compiles a small C file, so it needs R's own compiler tools (Rtools on Windows) — as every R package with compiled code does.

## Install

One package, `bentrix`, holds the client and the engine. From a clone of this repository:

```bash
R CMD INSTALL bentrix
```

It installs with no engine library: the engine's is opened on its first use, never at install.

## Connect

```r
library(bentrix)

b <- bx_connect("my-agent")
state <- b$workspace$get_state()
bench <- state$laboratories[[1]]$benches[[1]]$uri
p <- strsplit(sub("^bentrix://", "", bench), "/", fixed = TRUE)[[1]]
book <- b$trade$book(p[1], p[2], p[4])
```

`bx_connect(agent_key = "bxk_...")` - or `BENTRIX_AGENT_KEY` - presents a key made on this computer (Settings › Agents › Add an agent, or one made on your account page): the key is the bearer, nothing is paired and `local.secret` is not read. (`agent_key`, because `key` already means a table's key in R.) Keep a key in your own secret store, never in a repository; it is the whole of the agent's access, and Settings › Agents lists it, narrows it and revokes it.

A key made on **another** computer (`bxr_...`, from that computer's Settings › Agents › Add an agent) goes through the engine library, `libbentrix`, which Bentrix's installer puts in its folder (`BENTRIX_FFI` names the file and `BENTRIX_FFI_DIR` its folder, if it is elsewhere): the library opens a sealed link to that computer and this client talks to it through a door on this one, so no application needs to run here. The same `key` argument and `BENTRIX_AGENT_KEY` carry it; the link ends with the process.

## The engine in your own process

The same package's `bx_local` and its Gym (`bx_env`) run Bentrix's engine inside your program, with no window. The engine is Bentrix's own library, `libbentrix`, which Bentrix's installer puts in its folder (`%LOCALAPPDATA%\Programs\BENTRIX\libbentrix.dll` on Windows) and the binding finds there; `BENTRIX_FFI` (the file) or `BENTRIX_FFI_DIR` (its folder) names another. It runs for a computer signed in to Bentrix with Plus or Pro; with Free, connect to the running application as above.

## Changes

**0.3.906** - the R client's names were made R's own and a workbench's tables are data frames. The old names stay for one release and warn; what does not is listed first.

Breaks:

- A table answer of a workbench (`positions()`, `orders()`, `deals()`, `events()`, `bars()`) is a data frame by default, with one column per field in the engine's order (numbers as `numeric`, text and enumerated words as `character`) and those columns when it holds no row. It was a list of rows: `as = "list"` answers the list of rows again, and anything else is refused in words. A value the engine did not answer reads `NA`, never `0`. One record (`account()`, a quote, a step's candle) is a named list of the same fields. A position or an order stands in for its ticket as one row: `modify(positions[1, ], sl = 2300)`; two rows are refused in words.
- The application's catalogue is on a new major line (5; it was 4), and a client refuses an application on another major line (`verify_catalogue`): install the package that matches the application. In the new line a few arguments of `marketwatch_set_view`, `settings_set` and `settings_get` that served a market view Bentrix no longer offers were removed; the methods this SDK generates follow, and the application refuses a removed argument.

Still works for one release, and warns:

- Every export starts `bx_`: `bx_connect()`, `bx_client()`, `bx_pair()`, `bx_agents_dir()`, `bx_current_agents_dir()`, `bx_default_name()`, `bx_catalogue_version`, `bx_catalogue_digest`. `connect`, `bentrix_client`, `pair`, `agents_dir`, `current_agents_dir` and `default_name` are deprecated forwarders (`.Deprecated`); `CATALOGUE_VERSION` and `CATALOGUE_DIGEST` are aliases of the new constants (a constant cannot warn).

New:

- A client and a workbench print as what they are (`<bentrix workbench "walk" bentrix://...>`); every export and every domain has a help page, and `R CMD check` is clean.
- `bx_connect(agent_key =)` (or `BENTRIX_AGENT_KEY`): a key is the bearer and nothing is paired. A pairing is now made when `bx_connect` is called, not at the first call that needs the token. A key for another computer (`bxr_...`) is carried by the engine library's link. `bx_connect` follows the account's agents folder when a signed-in Bentrix points at it (`bx_current_agents_dir()`).

## Documentation

Every method, its arguments, the permission it needs and what it answers: **https://bentrix.net/en/docs/sdk/r/**

## Licence

MIT — see [LICENSE](https://github.com/bentrixhq/bentrix-r/blob/main/LICENSE). It covers this source code only: Bentrix's engine library (`libbentrix`) and the Bentrix application are Bentrix's own, under their own terms.
