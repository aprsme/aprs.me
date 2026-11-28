defmodule Aprsme.DeviceCache do
  @moduledoc """
  Caches device information and provides efficient lookup by identifier with wildcard matching.
  """

  use GenServer

  alias Aprsme.Cache
  alias Aprsme.DeviceIdentification
  alias Aprsme.Devices
  alias Aprsme.Repo

  require Logger

  @cache_name :device_cache
  @refresh_interval Cache.to_timeout(day: 1)

  # Client API

  @doc """
  Starts the DeviceCache GenServer.
  """
  def start_link(_opts) do
    GenServer.start_link(__MODULE__, [], name: __MODULE__)
  end

  @doc """
  Looks up a device by identifier using wildcard matching.
  Returns the device struct if found, or nil.
  """
  def lookup_device(nil), do: nil

  def lookup_device(identifier) when is_binary(identifier) do
    case Cache.get(@cache_name, :all_devices) do
      {:ok, nil} ->
        # Cache miss - trigger async refresh and return nil for now
        GenServer.cast(__MODULE__, :refresh_cache_async)
        nil

      {:ok, devices} when is_list(devices) ->
        find_matching_device(devices, identifier)

      _ ->
        nil
    end
  end

  @doc """
  Stores `devices` as the lookup catalogue, ranked most specific first.

  `lookup_device/1` returns the first match, so the order is the precedence: an
  exact identifier beats any wildcard pattern, and among wildcard patterns the
  one with the longest literal prefix wins (`APK0??` over `APK???`). Without it
  a model-specific entry loses to whichever generic pattern the table happened
  to list first.
  """
  @spec put_devices([struct()]) :: :ok
  def put_devices(devices) when is_list(devices) do
    _ = Cache.put(@cache_name, :all_devices, rank_devices(devices))
    :ok
  end

  # Server callbacks

  @impl true
  def init(_) do
    # Delay initial load to allow Redis connections to establish
    Process.send_after(self(), :initial_load, Application.get_env(:aprsme, :device_cache_initial_load_delay_ms, 1_000))

    {:ok, %{initial_load_done: false, refresh_ref: nil}}
  end

  @impl true
  def handle_cast(:refresh_cache_async, %{refresh_ref: ref} = state) when is_reference(ref) do
    # A refresh is already in flight; additional lookups must not enqueue
    # more full-table loads.
    {:noreply, state}
  end

  def handle_cast(:refresh_cache_async, state) do
    state =
      case Aprsme.BroadcastTaskSupervisor.async_execute(&load_devices_into_cache/0) do
        {:ok, pid} ->
          %{state | refresh_ref: Process.monitor(pid)}

        _ ->
          state
      end

    {:noreply, state}
  end

  @impl true
  def handle_info(:initial_load, state) do
    load_devices_into_cache()

    # Schedule periodic refresh
    Process.send_after(self(), :refresh_cache, @refresh_interval)
    {:noreply, %{state | initial_load_done: true}}
  end

  def handle_info(:refresh_cache, state) do
    # Give the upstream device catalog a chance to refresh first. The call is
    # a no-op while stored rows are less than a week old, so on a failed or
    # absent boot-time fetch this is the retry that eventually repopulates
    # the table. Blocking this GenServer for the fetch duration is fine: the
    # tick runs once a day and lookup_device/1 reads ETS, not the server.
    _ = DeviceIdentification.maybe_refresh_devices()
    load_devices_into_cache()

    # Schedule next refresh
    Process.send_after(self(), :refresh_cache, @refresh_interval)

    {:noreply, state}
  end

  def handle_info({:DOWN, ref, :process, _pid, _reason}, %{refresh_ref: ref} = state) do
    {:noreply, %{state | refresh_ref: nil}}
  end

  def handle_info(_message, state), do: {:noreply, state}

  # Private functions

  defp load_devices_into_cache do
    case load_devices() do
      # A DB failure or a pre-population read yields no devices; caching that
      # empty list with no TTL would suppress all lookups until the next daily
      # refresh. Only a non-empty result is stored — a failed/empty load is
      # treated as a cache miss so the next lookup triggers a refresh.
      [] ->
        :ok

      devices ->
        put_devices(devices)
    end
  end

  defp load_devices, do: load_devices_impl()

  defp load_devices_impl do
    case Application.get_env(:aprsme, :env) do
      :test -> []
      _ -> load_from_db()
    end
  end

  defp load_from_db do
    Repo.all(Devices)
  rescue
    error ->
      Logger.error("Failed to load devices from database: #{inspect(error)}")
      []
  end

  defp find_matching_device(devices, identifier) do
    Enum.find(devices, fn device ->
      pattern_matches?(device.identifier, identifier)
    end)
  end

  # Exact identifiers sort before wildcard patterns; wildcards sort by how much
  # of the identifier they pin down (longest literal prefix first). Stable, so
  # equally specific entries keep the table's order.
  defp rank_devices(devices) do
    Enum.sort_by(devices, fn device ->
      pattern = device.identifier

      if wildcard?(pattern), do: {1, -literal_prefix_length(pattern)}, else: {0, 0}
    end)
  end

  # `?` matches one character anywhere. `*` matches the rest of the identifier
  # but only as a trailing marker (`APTT*`); elsewhere it is a literal, as in
  # the Mic-E entries `*9` and `*v`.
  defp wildcard?(pattern), do: String.contains?(pattern, "?") or trailing_star?(pattern)

  defp trailing_star?(pattern), do: byte_size(pattern) > 1 and String.ends_with?(pattern, "*")

  defp literal_prefix_length(pattern) do
    case :binary.match(pattern, ["?", "*"]) do
      {position, _length} -> position
      :nomatch -> byte_size(pattern)
    end
  end

  defp pattern_matches?(pattern, identifier) do
    if wildcard?(pattern) do
      matches_wildcard_pattern?(pattern, identifier)
    else
      pattern == identifier
    end
  end

  defp matches_wildcard_pattern?(pattern, identifier) do
    regex_pattern = wildcard_pattern_to_regex_string(pattern)

    case Aprsme.RegexCache.get_or_compile(regex_pattern) do
      {:ok, regex} -> Regex.match?(regex, identifier)
      {:error, _} -> false
    end
  end

  # Converts a wildcard pattern to a regex string (for caching): `?` becomes
  # `.`, a trailing `*` becomes `.*`, everything else is matched literally.
  defp wildcard_pattern_to_regex_string(pattern) when is_binary(pattern) do
    {body, tail} =
      if trailing_star?(pattern), do: {binary_part(pattern, 0, byte_size(pattern) - 1), ".*"}, else: {pattern, ""}

    escaped =
      body
      |> String.split("?")
      |> Enum.map_join(".", &Regex.escape/1)

    "^" <> escaped <> tail <> "$"
  end
end
