# Mutation testing with a progress readout.
#
# `mix muex --verbose` prints one symbol per finished mutant and nothing else,
# so a long run gives no sense of how far along it is. This script runs muex,
# copies its output to tmp/muex/muex.log, and keeps tmp/muex/status.json
# updated as each mutant finishes. `status` reads that file and prints done,
# remaining, rate and an ETA based on the time since the first mutant started.
#
# Usage:
#   elixir scripts/muex.exs run [muex args...]   # e.g. run --files lib/aprsme/callsign.ex
#   elixir scripts/muex.exs status               # progress and ETA of the current run
#
# Concurrency: each mutant runs its own `mix test`, and every test BEAM opens
# pool_size (20) Postgres connections. With max_connections = 100, more than 3
# workers exhausts the server and failed checkouts count as killed mutants.

defmodule MuexProgress do
  @moduledoc false
  @dir "tmp/muex"
  @log Path.join(@dir, "muex.log")
  @status Path.join(@dir, "status.json")

  @symbols %{
    "·" => "killed",
    "×" => "survived",
    "-" => "invalid",
    "?" => "timeout",
    "≡" => "equivalent",
    "∅" => "no_coverage"
  }

  @default_args ["--concurrency", "3", "--timeout", "60000", "--preset", "phoenix"]

  def main(["run" | args]), do: run(args)
  def main(["status"]), do: status()

  def main(_) do
    IO.puts("usage: elixir scripts/muex.exs run [muex args...] | status")
    System.halt(64)
  end

  defp run(args) do
    File.mkdir_p!(@dir)
    File.write!(@log, "")
    muex_args = ["muex", "--verbose" | @default_args] ++ args

    state = %{
      args: muex_args,
      started_at: now(),
      testing_started_at: nil,
      finished_at: nil,
      exit_status: nil,
      total: nil,
      counts: Map.new(Map.values(@symbols), &{&1, 0}),
      header: "",
      tail: ""
    }

    write_status(state)

    {executable, args, path} = launcher(muex_args)

    port =
      Port.open({:spawn_executable, executable}, [
        :binary,
        :exit_status,
        :stderr_to_stdout,
        args: args,
        env: [{~c"MIX_ENV", ~c"test"}, {~c"PATH", String.to_charlist(path)}]
      ])

    loop(port, state)
  end

  # On macOS muex clones each sandbox's build directory with `cp -Rc`. The nix
  # `elixir` wrapper prepends GNU coreutils to PATH on every start, and GNU cp
  # rejects -c, so the first mutant on each worker turns invalid and leaves that
  # sandbox without a compiled app. Starting mix through the unwrapped launcher
  # (`<elixir>/lib/elixir/bin/elixir`, the same file the wrapper execs) with
  # /bin first keeps BSD cp for the muex VM. That launcher runs `erl` from PATH,
  # and nix wraps `erl` the same way, so tmp/muex/bin/erl execs the unwrapped
  # `.erl-wrapped` of the running Erlang. The `mix test` processes muex spawns
  # still start through the wrappers and never call cp.
  defp launcher(muex_args) do
    path = System.get_env("PATH", "")

    case :os.type() do
      {:unix, :darwin} ->
        elixir_bin = Path.expand("../../bin", :code.lib_dir(:elixir))
        args = [Path.join(elixir_bin, "mix") | muex_args]
        {Path.join(elixir_bin, "elixir"), args, Enum.join(["/bin", erl_dir(), path], ":")}

      _ ->
        {System.find_executable("mix"), muex_args, path}
    end
  end

  defp erl_dir do
    erlang_bin = Path.join(:code.root_dir(), "bin")
    unwrapped = Path.join(erlang_bin, ".erl-wrapped")

    if File.exists?(unwrapped) do
      shim_dir = @dir |> Path.join("bin") |> Path.expand()
      File.mkdir_p!(shim_dir)
      shim = Path.join(shim_dir, "erl")
      File.write!(shim, "#!/bin/sh\nexec #{unwrapped} \"$@\"\n")
      File.chmod!(shim, 0o755)
      shim_dir
    else
      erlang_bin
    end
  end

  defp loop(port, state) do
    receive do
      {^port, {:data, chunk}} ->
        File.write!(@log, chunk, [:append])
        IO.write(chunk)
        state = scan(state, chunk)
        write_status(state)
        loop(port, state)

      {^port, {:exit_status, code}} ->
        write_status(%{state | finished_at: now(), exit_status: code})
        System.halt(code)
    end
  end

  # muex writes each result as a color code, one symbol and a reset. Error text
  # from failing mutants lands in the same stream and contains "-" and "?", so
  # only color-wrapped symbols count. `tail` keeps the last bytes of the
  # previous chunk so a symbol split across two chunks still counts once.
  @symbol_re ~r/\e\[\d+m(·|×|-|\?|≡|∅)\e\[0m/
  @tail_bytes 16

  defp scan(state, chunk) do
    state = maybe_read_total(state, chunk)
    text = state.tail <> chunk
    skip = byte_size(state.tail)

    counts =
      @symbol_re
      |> Regex.scan(text, return: :index)
      |> Enum.filter(fn [{start, len} | _] -> start + len > skip end)
      |> Enum.reduce(state.counts, fn [_, {start, len}], acc ->
        Map.update!(acc, Map.fetch!(@symbols, binary_part(text, start, len)), &(&1 + 1))
      end)

    tail_start = max(byte_size(text) - @tail_bytes, 0)
    started = state.testing_started_at || if(done(counts) > 0, do: now())

    %{
      state
      | counts: counts,
        tail: binary_part(text, tail_start, byte_size(text) - tail_start),
        testing_started_at: started
    }
  end

  defp maybe_read_total(%{total: nil} = state, chunk) do
    header = state.header <> chunk

    case Regex.run(~r/Testing (\d+) mutation\(s\)/, header) do
      [_, total] -> %{state | total: String.to_integer(total), header: ""}
      nil -> %{state | header: header}
    end
  end

  defp maybe_read_total(state, _chunk), do: state

  defp status do
    case File.read(@status) do
      {:ok, json} -> json |> JSON.decode!() |> print_status()
      {:error, :enoent} -> IO.puts("No run found at #{@status}. Start one with: elixir scripts/muex.exs run")
    end
  end

  defp print_status(s) do
    counts = s["counts"]
    done = done(counts)
    total = s["total"]
    finished = s["finished_at"]

    IO.puts("args:     mix #{Enum.join(s["args"], " ")}")
    IO.puts("started:  #{fmt_time(s["started_at"])} (#{fmt_duration((finished || now()) - s["started_at"])} ago)")

    cond do
      finished ->
        IO.puts("finished: #{fmt_time(finished)}, exit status #{s["exit_status"]}")
        print_counts(counts, done, total)

      total == nil ->
        IO.puts("phase:    setup (loading files, generating mutations, compiling sandboxes)")

      done == 0 ->
        IO.puts("phase:    baseline test run, #{total} mutants queued")

      true ->
        elapsed = now() - s["testing_started_at"]
        rate = done / max(elapsed, 1)
        remaining = total - done
        eta = round(remaining / rate)

        IO.puts("progress: #{done}/#{total} (#{Float.round(done * 100 / total, 1)}%), #{remaining} left")
        IO.puts("rate:     #{Float.round(rate * 60, 1)} mutants/min over #{fmt_duration(elapsed)}")
        IO.puts("eta:      #{fmt_duration(eta)} (about #{fmt_time(now() + eta)})")
        print_counts(counts, done, total)
    end
  end

  defp print_counts(counts, done, total) do
    killed = counts["killed"] + counts["timeout"]
    scored = killed + counts["survived"]
    score = if scored > 0, do: "#{Float.round(killed * 100 / scored, 1)}%", else: "n/a"

    IO.puts(
      "counts:   killed #{counts["killed"]}, survived #{counts["survived"]}, timeout #{counts["timeout"]}, " <>
        "invalid #{counts["invalid"]}, equivalent #{counts["equivalent"]}, no coverage #{counts["no_coverage"]}"
    )

    IO.puts(
      "score:    #{score} so far (killed + timeout over killed + timeout + survived), #{done}/#{total || "?"} done"
    )
  end

  defp done(counts), do: counts |> Map.values() |> Enum.sum()

  defp write_status(state) do
    json =
      state
      |> Map.drop([:header, :tail])
      |> JSON.encode!()

    File.write!(@status <> ".tmp", json)
    File.rename!(@status <> ".tmp", @status)
  end

  defp now, do: System.os_time(:second)

  defp fmt_time(unix) do
    unix
    |> DateTime.from_unix!()
    |> DateTime.shift_zone!("Etc/UTC")
    |> Calendar.strftime("%Y-%m-%d %H:%M:%S UTC")
  end

  defp fmt_duration(seconds) do
    h = div(seconds, 3600)
    m = div(rem(seconds, 3600), 60)
    s = rem(seconds, 60)

    cond do
      h > 0 -> "#{h}h #{m}m"
      m > 0 -> "#{m}m #{s}s"
      true -> "#{s}s"
    end
  end
end

MuexProgress.main(System.argv())
