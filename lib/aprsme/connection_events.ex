defmodule Aprsme.ConnectionEvents do
  @moduledoc """
  Durable log of APRS-IS feed connect/disconnect transitions.

  `Aprsme.Is` calls `record/2` on every socket transition. The feed GenServer
  only carries current state in memory, so this table is what lets the status
  page answer "was the feed down overnight" after a process restart.
  """

  import Ecto.Query

  alias Aprsme.ConnectionEvent
  alias Aprsme.Repo

  require Logger

  @doc """
  Appends a transition. Never raises: a broken event write must not take down
  the feed GenServer that reports it.
  """
  @spec record(:connected | :disconnected, String.t() | nil) :: :ok | {:error, term()}
  def record(event, reason \\ nil) when event in [:connected, :disconnected] do
    %ConnectionEvent{}
    |> ConnectionEvent.changeset(%{
      event: event,
      reason: reason,
      inserted_at: DateTime.utc_now()
    })
    |> Repo.insert()
    |> case do
      {:ok, _row} -> :ok
      {:error, changeset} -> {:error, changeset}
    end
  rescue
    error ->
      Logger.warning("failed to record connection event #{event}: #{Exception.message(error)}")
      {:error, error}
  end

  @doc """
  The most recent outage: the newest `disconnected` event, paired with the
  first `connected` event after it. `ended_at`/`duration_seconds` are nil and
  `ongoing` is true while the feed is still down.
  """
  @spec last_outage() ::
          %{
            disconnected_at: DateTime.t(),
            ended_at: DateTime.t() | nil,
            duration_seconds: non_neg_integer() | nil,
            reason: String.t() | nil,
            ongoing: boolean()
          }
          | nil
  def last_outage do
    disconnect =
      Repo.one(
        from e in ConnectionEvent,
          where: e.event == :disconnected,
          order_by: [desc: e.inserted_at],
          limit: 1
      )

    case disconnect do
      nil ->
        nil

      %ConnectionEvent{} = disconnect ->
        reconnect =
          Repo.one(
            from e in ConnectionEvent,
              where: e.event == :connected and e.inserted_at > ^disconnect.inserted_at,
              order_by: [asc: e.inserted_at],
              limit: 1
          )

        %{
          disconnected_at: disconnect.inserted_at,
          ended_at: reconnect && reconnect.inserted_at,
          duration_seconds: reconnect && DateTime.diff(reconnect.inserted_at, disconnect.inserted_at),
          reason: disconnect.reason,
          ongoing: is_nil(reconnect)
        }
    end
  end

  @doc """
  Fraction of the last `hours` the feed was connected, as a float in 0.0..1.0.
  Returns nil when the log is empty: with no baseline event there is no
  honest answer.
  """
  @spec uptime_fraction(pos_integer()) :: float() | nil
  def uptime_fraction(hours) when is_integer(hours) and hours > 0 do
    window_start = DateTime.shift(DateTime.utc_now(), hour: -hours)
    events = events_since(window_start)

    case baseline(window_start, events) do
      nil -> nil
      initially_connected -> uptime_seconds(events, initially_connected, window_start) / (hours * 3600)
    end
  end

  # Connected state at window start: the last transition before it, or, when
  # the log starts inside the window, the opposite of its first event (a
  # disconnect implies the feed was up before, a connect implies it was down).
  defp baseline(window_start, []) do
    state_at(window_start)
  end

  defp baseline(window_start, events) do
    case state_at(window_start) do
      nil -> hd(events).event != :connected
      connected -> connected
    end
  end

  # Whether the feed was connected at `time`: the last transition before it,
  # or nil when the log is empty.
  defp state_at(time) do
    from(e in ConnectionEvent,
      where: e.inserted_at <= ^time,
      order_by: [desc: e.inserted_at],
      limit: 1,
      select: e.event
    )
    |> Repo.one()
    |> case do
      nil -> nil
      :connected -> true
      :disconnected -> false
    end
  end

  defp events_since(time) do
    Repo.all(
      from e in ConnectionEvent,
        where: e.inserted_at > ^time,
        order_by: [asc: e.inserted_at],
        select: %{event: e.event, inserted_at: e.inserted_at}
    )
  end

  # Walk the event log inside the window, accumulating connected seconds. The
  # baseline covers window_start until the first event; the tail after the
  # last event counts when the final state is connected.
  defp uptime_seconds(events, connected, window_start) do
    {seconds, last_time, connected} =
      Enum.reduce(events, {0, window_start, connected}, fn event, {seconds, last_time, connected} ->
        delta =
          if connected do
            max(DateTime.diff(event.inserted_at, last_time), 0)
          else
            0
          end

        {seconds + delta, event.inserted_at, event.event == :connected}
      end)

    if connected do
      seconds + max(DateTime.diff(DateTime.utc_now(), last_time), 0)
    else
      seconds
    end
  end
end
