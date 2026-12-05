defmodule Aprsme.WeatherFlagBackfillTest do
  use Aprsme.DataCase, async: true

  import ExUnit.CaptureLog

  alias Aprsme.Packet
  alias Aprsme.WeatherFlagBackfill

  describe "run/1" do
    test "flags stored rows whose weather columns were populated without the flag" do
      # The shape ingest used to store before `Packet.put_has_weather/1`:
      # weather columns set, flag false, therefore invisible to every weather
      # read and absent from the partial GiST index.
      misflagged = insert_packet("BACKFILL-1", %{temperature: 71.0, humidity: 55.0, has_weather: false})
      rain_only = insert_packet("BACKFILL-2", %{rain_since_midnight: 0.25, has_weather: false})
      plain = insert_packet("BACKFILL-3", %{has_weather: false})
      already_flagged = insert_packet("BACKFILL-4", %{temperature: 60.0, has_weather: true})

      assert WeatherFlagBackfill.run(Repo) >= 2

      assert reload(misflagged).has_weather
      assert reload(rain_only).has_weather
      assert reload(already_flagged).has_weather
      # No weather column, so the flag has to stay false: flagging it would put a
      # row with nothing to render into the weather index and the weather page.
      refute reload(plain).has_weather
    end

    test "is a no-op the second time" do
      packet = insert_packet("BACKFILL-5", %{pressure: 1013.2, has_weather: false})

      assert WeatherFlagBackfill.run(Repo) >= 1
      assert WeatherFlagBackfill.run(Repo) == 0

      assert reload(packet).has_weather
    end
  end

  describe "run/1 logging" do
    test "logs each partition that had rows repaired" do
      insert_packet("BACKFILL-LOG-1", %{temperature: 71.0, has_weather: false})

      log = capture_log(fn -> assert WeatherFlagBackfill.run(Repo) >= 1 end)

      assert log =~ ~r/weather flag backfill: repaired [1-9]\d* rows in packets/
    end

    test "logs nothing when no rows needed repair" do
      insert_packet("BACKFILL-LOG-2", %{has_weather: false})

      log = capture_log(fn -> assert WeatherFlagBackfill.run(Repo) == 0 end)

      refute log =~ "weather flag backfill"
    end
  end

  defp insert_packet(sender, attrs) do
    Repo.insert!(
      struct(
        %Packet{
          sender: sender,
          base_callsign: sender,
          data_type: "position",
          received_at: DateTime.truncate(DateTime.utc_now(), :second),
          has_position: false
        },
        attrs
      )
    )
  end

  defp reload(packet), do: Repo.get_by!(Packet, id: packet.id, received_at: packet.received_at)
end
