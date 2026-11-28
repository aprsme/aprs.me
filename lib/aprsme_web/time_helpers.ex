defmodule AprsmeWeb.TimeHelpers do
  @moduledoc """
  Shared helpers for formatting time and dates in the web layer.
  """
  use Gettext, backend: AprsmeWeb.Gettext

  @doc """
  Returns a DateTime that is the specified number of hours before now.
  """
  @spec hours_ago(number()) :: DateTime.t()
  def hours_ago(hours) when is_number(hours) do
    DateTime.shift(DateTime.utc_now(), hour: -hours)
  end

  @doc """
  Returns a DateTime that is the specified number of days before now.
  """
  @spec days_ago(number()) :: DateTime.t()
  def days_ago(days) when is_number(days) do
    DateTime.shift(DateTime.utc_now(), day: -days)
  end

  @type time_range_atom :: :last_hour | :last_day | :last_two_days | :last_week

  @doc """
  Returns a tuple of {start_time, end_time} for common time ranges.
  """
  @spec time_range(time_range_atom()) :: {DateTime.t(), DateTime.t()}
  def time_range(:last_hour), do: {hours_ago(1), DateTime.utc_now()}
  def time_range(:last_day), do: {hours_ago(24), DateTime.utc_now()}
  def time_range(:last_two_days), do: {hours_ago(48), DateTime.utc_now()}
  def time_range(:last_week), do: {hours_ago(24 * 7), DateTime.utc_now()}

  @doc """
  Returns a human-readable string for how long ago the given DateTime was.
  """
  @spec time_ago_in_words(nil | NaiveDateTime.t() | DateTime.t()) :: String.t()
  def time_ago_in_words(nil), do: gettext("unknown time") <> " " <> gettext("ago")

  def time_ago_in_words(%NaiveDateTime{} = naive_datetime) do
    # Convert NaiveDateTime to DateTime assuming UTC
    datetime = DateTime.from_naive!(naive_datetime, "Etc/UTC")
    time_ago_in_words(datetime)
  end

  def time_ago_in_words(datetime), do: time_ago_in_words(DateTime.utc_now(), datetime)

  @doc """
  Like `time_ago_in_words/1`, but measured against an explicit `now`.

  LiveView templates pass a `now` assign so the rendered age depends on a
  clock assign and is recomputed whenever that assign ticks, even when the
  timestamp itself has not changed.
  """
  @spec time_ago_in_words(DateTime.t(), nil | NaiveDateTime.t() | DateTime.t()) :: String.t()
  def time_ago_in_words(_now, nil), do: time_ago_in_words(nil)

  def time_ago_in_words(now, %NaiveDateTime{} = naive_datetime) do
    time_ago_in_words(now, DateTime.from_naive!(naive_datetime, "Etc/UTC"))
  end

  def time_ago_in_words(now, datetime) do
    diff_seconds = DateTime.diff(now, datetime, :second)

    format_time_diff(diff_seconds) <> " " <> gettext("ago")
  end

  @spec format_time_diff(integer()) :: String.t()
  defp format_time_diff(seconds) when seconds < 60, do: gettext("less than a minute")
  defp format_time_diff(seconds) when seconds < 120, do: gettext("1 minute")
  defp format_time_diff(seconds) when seconds < 3600, do: gettext("%{count} minutes", count: div(seconds, 60))
  defp format_time_diff(seconds) when seconds < 7200, do: gettext("1 hour")
  defp format_time_diff(seconds) when seconds < 86_400, do: gettext("%{count} hours", count: div(seconds, 3600))
  defp format_time_diff(seconds) when seconds < 172_800, do: gettext("1 day")
  defp format_time_diff(seconds) when seconds < 2_592_000, do: gettext("%{count} days", count: div(seconds, 86_400))
  defp format_time_diff(seconds) when seconds < 5_184_000, do: gettext("1 month")

  defp format_time_diff(seconds) when seconds < 31_536_000,
    do: gettext("%{count} months", count: div(seconds, 2_592_000))

  defp format_time_diff(seconds) when seconds < 63_072_000, do: gettext("1 year")
  defp format_time_diff(seconds), do: gettext("%{count} years", count: div(seconds, 31_536_000))

  @doc """
  Converts various timestamp formats into a standard DateTime object.
  Handles ISO 8601 strings, Unix timestamps in milliseconds, and existing
  DateTime or NaiveDateTime structs.
  """
  @spec to_datetime(String.t() | integer() | DateTime.t() | NaiveDateTime.t() | any()) :: DateTime.t() | nil
  def to_datetime(%DateTime{} = dt), do: dt
  def to_datetime(%NaiveDateTime{} = ndt), do: DateTime.from_naive!(ndt, "Etc/UTC")
  def to_datetime(ts) when is_integer(ts), do: DateTime.from_unix!(ts, :millisecond)

  def to_datetime(ts) when is_binary(ts) do
    case DateTime.from_iso8601(ts) do
      {:ok, dt, _} -> dt
      _ -> nil
    end
  end

  def to_datetime(_), do: nil
end
