# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## Unreleased

### Added

- Fuel, a limit on how many instructions a state may run: `luerl:set_fuel/2`
  and `luerl:get_fuel/1`. Each instruction takes one unit and when none are
  left the call ends with the error `out_of_fuel`, which `pcall` does not
  catch. The count is exact, the state survives, and the caller can read how
  much was used. The default, `infinity`, is no limit.
- `luerl_sandbox:run/3` takes `max_fuel`. When the fuel runs out the reply is
  `{lua_error,out_of_fuel,State}`: the Lua code is stopped where it is and the
  state comes back, where passing `max_time` or `max_reductions` kills the
  process and loses it.

### Changed

- A `luerl_sandbox` run which is given none of `max_fuel`, `max_time` and
  `max_reductions` now has fuel for 1000000 instructions as well as its 100
  msecs. If it runs more than that it ends with `out_of_fuel` and its state,
  where it used to run on to the end or to `{error,timeout}`. A run which is
  given a limit of its own, and the old `run/4,5`, are as before.

### Fixed

- `luerl:call_function/3` with a path, and `luerl:call_method_dec/4`, exited
  with a `badmatch` when looking up the function failed, as it can when a
  table on the way has an `__index` metamethod. They now return the error.
- A library function used as its own metamethod, as in
  `setmetatable(t, {__tostring = tostring})`, made `tostring(t)` call itself
  until the memory was gone. Calls from Erlang functions into Lua code can
  now be nested 200 deep, as in Lua, and then it is the error `C stack
  overflow`.
- `pcall` makes a string of the error value, which calls its `__tostring`
  metamethod, and then went on in the state from before that call, so
  everything the metamethod had done was undone.
- A table whose `__index`, `__newindex` or `__call` is a table which leads
  back to itself, the simplest being `setmetatable(t, {__index = t})`, made
  an index of a missing key, or a call, never return. Such a chain is now
  followed 2000 times, as in Lua, and then it is the error `'__index' chain
  too long; possibly a loop`.
- `string.format("%s", v)` turned any error in the `__tostring` metamethod of
  `v` into a bad argument error, raised in the state from before the call, so
  everything the metamethod had done was undone. The error is now the
  metamethod's own, and what it did is kept. A `__tostring` which returns
  nothing is an error and no longer crashes.
- local function losing its name in luerl:get_stacktrace/1
- `string.format("%.0f", ...)` (and `%.0e`, `%.0g`) raised `badarg` instead
  of formatting, because Erlang's own `io_lib:format("~.*f"/"~.*e"/"~.*g", ...)`
  cannot represent every precision C's `printf` (and Lua's `%f`/`%e`/`%g`,
  defined the same way) allows: `~f`/`~g` both refuse precision 0, and `~e`
  refuses anything below 2 (its own "precision" counts the leading digit
  too). `%.0f` now rounds to the nearest integer and omits the decimal
  point directly, matching C; `%.0g` clamps to precision 1, matching C's
  own stated rule ("if the precision is zero, it is taken as 1"); `%.0e`
  formats at Erlang's floor (1 fractional digit, already correctly rounded
  and renormalised by Erlang itself) and rounds that last digit away by
  hand, including the renormalisation that step can itself still trigger
  (9.5 and 9.96 both correctly become `1e+1`, not `10e+0`).

## [1.5.1]

### Fixed

- badges and logo in documentation
- illegal_token displaying integer value instead of characters

## [1.5.0]

### Changed

- luerl_io with some basic io functions added
- main Luerl discussions moved from slack to discord
- tostring can now handle __tostring and __name metakeys
- add ex_doc and move current docs to doc_legacy to avoid collisions

### Fixed

- luerl_scan is now Lua compliant and doesn't do utf-8 encoding
- cleanup parser and fix handling of local functions
- scanner now does Lua compliant numbers and strings
- improve handling of string.format
- add attributes for local variables
- add typespecs to make dialyzer happy
- improve documentation info in files
- README now links to discord instead
- fix pcall error messages

## [1.4.1]

### Fixed

- Move `doc/` folder to `doc_legacy/` so it doesn't collide with `ex_doc` artificats


## [1.4.0]

This version was not released to Hex.pm due to a build issue

### Changed

- (breaking) `luerl:get_private` returns `{ok, Val} | error` tuple

### Fixed

- files with only comments can now be loaded
- atoms are now decoded as strings
- Erlang functions that return errors are now properly propagated upward and state is updated
- binary error messages captured in pcall are not formatted


[unreleased]: https://github.com/olivierlacan/keep-a-changelog/compare/v1.4.1...HEAD
[1.3.0]: https://github.com/rvirding/luerl/compare/v1.4.0...v1.4.1
[1.3.0]: https://github.com/rvirding/luerl/compare/v1.3.0...v1.4.0
[1.3.0]: https://github.com/rvirding/luerl/compare/v1.2.3...v1.3.0
[1.2.3]: https://github.com/rvirding/luerl/compare/v1.2.2...v1.2.3
