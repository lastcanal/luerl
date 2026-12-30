defmodule Luerl.MixProject do
  use Mix.Project

  # Fork of Luerl (https://github.com/rvirding/luerl), based on upstream develop
  # 7d09d1f (2026-12: 1.5.1 + the private store as a GC root, string.gmatch,
  # C-printf float formatting, correctly rounded float literals). On top of it,
  # one commit per topic in ../../vendor/luerl branch `pds` (= this tree):
  #
  #   - branch `fuel`, the pull request for upstream: five fixes (string.format
  #     and pcall kept an earlier state around __tostring; metamethod chains
  #     that loop; a depth limit for Erlang and Lua calling each other;
  #     call_function's failed lookup), instruction fuel, the oracle test that
  #     counts real dispatches against fuel used, and luerl_sandbox's max_fuel;
  #   - the scanner fixes, and/or single values, tonumber's base, pcall's raw
  #     error object, string-library conformance, string.pack, utf8,
  #     set_max_string, the conformance notes, this packaging;
  #   - fuel charged for work inside built-ins (matcher steps, ranges, sort,
  #     load; set_max_match_steps), and table length as a border found by
  #     halving (branch `table-length` is its upstream pull request).
  #
  # Dropped at the 2026-12-30 rebase for upstream's own: our gmatch and our
  # %.0f/%.0e/%.0g. History: #211; docs/forks.md.
  #
  # This mix.exs lets the otherwise rebar3-based Erlang app build as a plain
  # path dep of ../../mix.exs: Mix picks the `mix` manager over rebar3 whenever
  # a mix.exs is present, so rebar.config and src/luerl.app.src are not
  # consulted. It compiles into server/_build; a standalone `mix compile` here
  # gets its own forks/luerl/_build but shares server/deps and server/mix.lock
  # (deps_path/lockfile below).
  #
  # See VERSION for the upstream-tracked version string.
  @version "1.5.1"

  def project do
    [
      app: :luerl,
      version: @version,
      deps_path: "../../deps",
      lockfile: "../../mix.lock",
      language: :erlang,
      # Luerl ships a leex scanner (luerl_scan.xrl) and a yecc parser
      # (luerl_parse.yrl); these compilers must run before :erlang so the
      # generated modules exist on a clean build.
      compilers: [:leex, :yecc] ++ Mix.compilers(),
      erlc_paths: ["src"],
      erlc_options: erlc_options(),
      deps: []
    ]
  end

  def application do
    [
      extra_applications: [:kernel, :stdlib],
      mod: {:luerl_app, []}
    ]
  end

  # Luerl uses `-ifdef` guards to adapt to the running OTP version (table
  # storage backend, `rand` vs the removed `random` module, stacktrace syntax,
  # OTP-27 doc attributes, …). Upstream computes these in `get_comp_opts.escript`
  # for its Makefile build; we replicate the same version-gated `-D` defines here
  # so a `mix compile` matches what rebar3/make would produce.
  defp erlc_options do
    version = otp_release()

    thresholds = [
      {17, :HAS_MAPS},
      {18, :HAS_FULL_KEYS},
      {19, :NEW_REC_CORE},
      {19, :NEW_RAND},
      {20, :NEW_BOOL_GUARD},
      {20, :HAS_FLOOR},
      {20, :HAS_CEIL},
      {21, :NEW_STACKTRACE},
      {23, :EEP48},
      {27, :OTP27_MAYBE}
    ]

    defines = for {min, flag} <- thresholds, version >= min, do: {:d, flag, true}

    [:debug_info, {:i, ~c"src"}, {:i, ~c"include"} | defines]
  end

  defp otp_release do
    :erlang.system_info(:otp_release) |> List.to_integer()
  rescue
    _ -> 27
  end
end
