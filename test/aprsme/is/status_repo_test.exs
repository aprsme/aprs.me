defmodule Aprsme.Is.StatusRepoTest do
  use Aprsme.DataCase, async: false

  alias Aprsme.Is

  describe "handle_call(:get_status, ...)" do
    test "answers from in-memory state without touching the database" do
      test_pid = self()
      handler_id = {__MODULE__, :repo_queries}

      :ok =
        :telemetry.attach(
          handler_id,
          [:aprsme, :repo, :query],
          fn _event, _measurements, _metadata, _config -> send(test_pid, :repo_query_observed) end,
          nil
        )

      state = %Is{
        socket: nil,
        server: "test.aprs.example",
        port: 14_580,
        connected_at: nil,
        login_params: %Is.LoginParams{user_id: "TEST", filter: "r/33/-96/100"},
        packet_stats: %Is.PacketStats{}
      }

      try do
        started = System.monotonic_time(:millisecond)
        assert {:reply, status, ^state} = Is.handle_call(:get_status, {self(), make_ref()}, state)
        elapsed = System.monotonic_time(:millisecond) - started

        assert status.connected == false
        # The caller of get_status/0 fills in the storage stats itself; the
        # GenServer reply must not depend on Postgres.
        assert status.stored_packet_count == nil
        assert status.oldest_packet_timestamp == nil
        refute_received :repo_query_observed
        assert elapsed < 100
      after
        :telemetry.detach(handler_id)
      end
    end
  end
end
