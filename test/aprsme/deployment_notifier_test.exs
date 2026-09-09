defmodule Aprsme.DeploymentNotifierTest do
  # async: false — mutates the global :deployed_at application env.
  use ExUnit.Case, async: false

  alias Aprsme.DeploymentNotifier

  describe "handle_info(:notify_deployment, state)" do
    test "broadcasts :new_deployment over Aprsme.PubSub with the release timestamp" do
      now = DateTime.utc_now()
      previous = Application.get_env(:aprsme, :deployed_at)
      Application.put_env(:aprsme, :deployed_at, now)

      on_exit(fn ->
        if previous do
          Application.put_env(:aprsme, :deployed_at, previous)
        else
          Application.delete_env(:aprsme, :deployed_at)
        end
      end)

      :ok = Phoenix.PubSub.subscribe(Aprsme.PubSub, "deployment_events")

      assert {:noreply, %{}} = DeploymentNotifier.handle_info(:notify_deployment, %{})

      assert_receive {:new_deployment, %{deployed_at: ^now}}, 1000
    end
  end
end
