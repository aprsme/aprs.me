defmodule Aprsme.DeviceIdentification do
  @moduledoc """
  Handles APRS device identification based on the APRS device identification database.
  """
  import Ecto.Query

  alias Aprsme.CircuitBreaker
  alias Aprsme.Devices
  alias Aprsme.Repo

  require Logger

  @url "https://aprs-deviceid.aprsfoundation.org/tocalls.dense.json"
  @week_seconds 7 * 24 * 60 * 60

  def maybe_refresh_devices do
    last = fetch_most_recent_device()
    refresh_if_stale(last, to_datetime(last && last.updated_at))
  end

  defp fetch_most_recent_device do
    Repo.one(from d in Devices, order_by: [desc: d.updated_at], limit: 1)
  rescue
    _ -> nil
  end

  defp to_datetime(%NaiveDateTime{} = naive), do: DateTime.from_naive!(naive, "Etc/UTC")
  defp to_datetime(%DateTime{} = dt), do: dt
  defp to_datetime(_), do: nil

  # No devices at all — always refresh.
  defp refresh_if_stale(nil, _last_time), do: fetch_and_upsert_devices()

  # Stored rows but unknown timestamp — treat as stale.
  defp refresh_if_stale(_last, nil), do: fetch_and_upsert_devices()

  defp refresh_if_stale(_last, last_time) do
    age_seconds = DateTime.diff(DateTime.utc_now(), last_time)
    if age_seconds > @week_seconds, do: fetch_and_upsert_devices(), else: :ok
  end

  # The Devices schema uses :naive_datetime for its timestamps, so insert_all
  # needs a NaiveDateTime, not a DateTime.
  defp now_for_insert, do: NaiveDateTime.utc_now(:second)

  defp fetch_and_upsert_devices do
    url = Application.get_env(:aprsme, :device_id_url, @url)

    result =
      case CircuitBreaker.call(:aprs_foundation_api, fn -> fetch_devices_from_url(url) end, 15_000) do
        {:ok, result} -> result
        {:error, reason} -> {:error, reason}
      end

    case result do
      {:error, reason} ->
        Logger.warning("Device identification refresh failed: #{inspect(reason)}")
        {:error, reason}

      ok ->
        ok
    end
  end

  defp fetch_devices_from_url(url) do
    req_opts = Application.get_env(:aprsme, :device_id_req_opts, [])

    case Req.get(url, req_opts) do
      {:ok, %Req.Response{status: 200, body: body}} ->
        upsert_devices(body)

      {:ok, %Req.Response{status: status}} ->
        {:error, {:http_error, status}}

      {:error, reason} ->
        {:error, reason}
    end
  end

  defp upsert_devices(json) do
    tocalls = Map.get(json, "tocalls", %{})
    mice = Map.get(json, "mice", %{})
    micelegacy = Map.get(json, "micelegacy", %{})
    now = now_for_insert()

    all_devices =
      Enum.flat_map([tocalls, mice, micelegacy], fn group ->
        Enum.map(group, fn {identifier, attrs} ->
          process_device_attrs(attrs, identifier, now)
        end)
      end)

    # A payload that parses to zero devices (missing/renamed "tocalls",
    # "mice", "micelegacy" keys) must not wipe the table — a 200 response
    # with a schema change is an error, not an empty database.
    if all_devices == [] do
      {:error, :empty_device_payload}
    else
      {:ok, _result} =
        Repo.transaction(fn ->
          Repo.delete_all(Devices)
          Repo.insert_all(Devices, all_devices)
        end)

      :ok
    end
  end

  # Whitelist of JSON keys that map directly to Devices schema fields.
  # Using an explicit list avoids String.to_atom on untrusted input.
  @device_fields ~w(identifier class model vendor os contact features)

  defp process_device_attrs(attrs, identifier, now) do
    attrs
    |> Map.put("identifier", identifier)
    |> Map.update("features", nil, &normalize_features/1)
    |> Map.take(@device_fields)
    |> Map.new(fn {k, v} -> {String.to_existing_atom(k), v} end)
    |> Map.put(:inserted_at, now)
    |> Map.put(:updated_at, now)
  end

  defp normalize_features(features) when is_list(features), do: features
  defp normalize_features(nil), do: nil
  defp normalize_features(other), do: [other]

  @doc """
  Looks up a device by identifier, using ? as a single-character wildcard.
  Returns the device struct if found, or nil.

  Note: This function requires the devices table to be seeded and a running Repo context.
  """
  def lookup_device_by_identifier(nil), do: nil

  def lookup_device_by_identifier(identifier) when is_binary(identifier) do
    Aprsme.DeviceCache.lookup_device(identifier)
  end
end
