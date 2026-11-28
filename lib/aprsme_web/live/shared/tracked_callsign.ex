defmodule AprsmeWeb.Live.Shared.TrackedCallsign do
  @moduledoc """
  The "track callsign X" concept shared by the map LiveView.

  Tracking a callsign answers three questions that were previously answered
  in six places with subtly different matching:

    * which packets belong to the station (`matches?/2` — the `:exact`
      variant: the packet's `:sender` equals the tracked callsign),
    * what to center the map on (`latest_packet` — newest packet overall,
      `positioned_packet` — newest *positioned* packet for centering),
    * which sibling SSIDs to offer (`other_ssids` — same base callsign,
      active in the last hour).
  `fetch/1` loads the DB-backed fields once; consumers assign the result and
  never re-derive it. All DB access is wrapped so a connection failure (tests,
  a blip) degrades to an empty tracking state instead of crashing the view.
  """

  alias Aprsme.Callsign
  alias Aprsme.Packets
  alias AprsmeWeb.Live.Shared.CoordinateUtils
  alias Phoenix.LiveView.Socket

  defstruct [:callsign, :latest_packet, :positioned_packet, :other_ssids]

  @type t :: %__MODULE__{
          callsign: String.t(),
          latest_packet: map() | nil,
          positioned_packet: map() | nil,
          other_ssids: [map()]
        }

  @doc """
  Fetch everything tracking `callsign` needs from the database.

  `""`/`nil` short-circuits to an empty state without touching the database.
  """
  @spec fetch(String.t() | nil) :: t()
  def fetch(callsign) when callsign in [nil, ""], do: new("")

  def fetch(callsign) when is_binary(callsign) do
    %__MODULE__{
      callsign: Callsign.normalize(callsign),
      latest_packet: callsign |> Packets.get_latest_packet_for_callsign() |> reject_killed(),
      positioned_packet: positioned_packet(callsign),
      other_ssids: Packets.get_other_ssids(callsign)
    }
  rescue
    # Handle database connection errors gracefully (especially in tests).
    _ -> new(callsign)
  end

  @doc "An empty tracking state for `callsign` (DB fields unloaded)."
  @spec new(String.t() | nil) :: t()
  def new(callsign \\ nil) do
    %__MODULE__{callsign: Callsign.normalize(callsign), other_ssids: []}
  end

  @doc "Whether any callsign is tracked."
  @spec tracking?(t() | nil) :: boolean()
  def tracking?(%__MODULE__{callsign: callsign}), do: callsign not in [nil, ""]
  def tracking?(_), do: false

  @doc """
  Whether `packet`'s sender belongs to this tracked callsign.

  Uses the `:exact` matching variant — the map shows a station's packets
  only when the sender equals the tracked callsign; sibling SSIDs are
  surfaced through `other_ssids` instead.
  """
  @spec matches?(t() | nil, map() | term()) :: boolean()
  def matches?(%__MODULE__{callsign: callsign}, packet) do
    Callsign.matches?(packet_sender(packet), callsign, :exact)
  end

  def matches?(_tracked, _packet), do: false

  @doc """
  Assign the tracking fields onto `socket` in one step.

  Writes `:tracked_callsign`, `:tracked_callsign_latest_packet`, and
  `:other_ssids` together so the three can never drift apart.
  """
  @spec apply(Socket.t(), t()) :: Socket.t()
  def apply(socket, %__MODULE__{} = tracked) do
    Phoenix.Component.assign(socket,
      tracked_callsign: tracked.callsign,
      tracked_callsign_latest_packet: tracked.latest_packet,
      other_ssids: tracked.other_ssids
    )
  end

  @doc """
  The latest positioned packet for `callsign` straight from the DB, or `nil`
  on any failure — the mount-time centering path's single query.
  """
  @spec positioned_packet(binary()) :: Aprsme.Packet.t() | nil
  def positioned_packet(callsign) when is_binary(callsign) do
    callsign
    |> Packets.get_latest_positioned_packet_for_callsign()
    |> reject_killed()
  rescue
    _ -> nil
  end

  @doc """
  The packet to prefer as `tracked_callsign_latest_packet` when a live packet
  arrives: positioned packets win, then newer timestamps, then the incumbent.
  """

  # --- Private ----------------------------------------------------------------

  @spec preferred_latest(map() | nil, map()) :: map()
  def preferred_latest(nil, packet), do: packet

  def preferred_latest(current_packet, incoming_packet) do
    cond do
      killed?(incoming_packet) -> current_packet
      killed?(current_packet) -> incoming_packet
      positioned?(incoming_packet) -> incoming_packet
      positioned?(current_packet) -> current_packet
      newer?(incoming_packet, current_packet) -> incoming_packet
      true -> current_packet
    end
  end

  @doc """
  The packet to center the map on: the latest packet if it carries a
  position, else the latest positioned packet, else `nil`.
  """
  @spec positioned_for_centering(t()) :: map() | nil
  def positioned_for_centering(%__MODULE__{latest_packet: latest, positioned_packet: positioned}) do
    cond do
      killed?(latest) -> nil
      positioned?(latest) -> latest
      true -> positioned
    end
  end

  defp packet_sender(packet) when is_map(packet) do
    # Pipeline packets are atom-keyed; hand-built/JS payloads may be string-keyed.
    case Map.get(packet, :sender) do
      nil -> Map.get(packet, "sender")
      sender -> sender
    end
  end

  defp packet_sender(_), do: nil

  defp reject_killed(nil), do: nil
  defp reject_killed(packet), do: if(killed?(packet), do: nil, else: packet)

  defp killed?(nil), do: false

  defp killed?(packet) when is_map(packet),
    do: Map.get(packet, :is_killed) == true or Map.get(packet, "is_killed") == true

  defp killed?(_), do: false

  # preferred_latest/2 mirrors the old Index.preferred_tracked_packet/2:
  # CoordinateUtils.has_position_data?/1 accepts atom or string keys and a
  # position inside :data_extended, so a packet "has a position" in any of
  # the shapes the pipeline produces.
  defp positioned?(packet) when is_map(packet), do: CoordinateUtils.has_position_data?(packet)
  defp positioned?(_), do: false

  defp newer?(left, right) do
    case {received_at(left), received_at(right)} do
      {%DateTime{} = left_dt, %DateTime{} = right_dt} ->
        DateTime.after?(left_dt, right_dt)

      {%NaiveDateTime{} = left_dt, %NaiveDateTime{} = right_dt} ->
        NaiveDateTime.after?(left_dt, right_dt)

      _ ->
        false
    end
  end

  defp received_at(packet), do: if(is_map(packet), do: Map.get(packet, :received_at))
end
