defmodule AprsmeWeb.MapLive.Subscriptions do
  @moduledoc """
  Manages Phoenix.PubSub subscriptions and connection lifecycle for the map LiveView.
  Extracted from Index to reduce module size.
  """

  import Phoenix.Component, only: [assign: 2, assign: 3]
  import Phoenix.LiveView, only: [connected?: 1, put_flash: 3]

  alias AprsmeWeb.Live.Shared.ViewportSubscription
  alias Phoenix.LiveView.Socket
  alias Phoenix.PubSub

  require Logger

  @doc """
  Set up spatial and PubSub subscriptions for a newly mounted socket.
  Only creates subscriptions when the socket is connected (LiveSocket).
  """
  @spec setup(Socket.t(), map()) :: Socket.t()
  def setup(socket, initial_bounds) do
    do_setup(socket, initial_bounds, connected?(socket))
  end

  @doc """
  Clean up all subscriptions and timers when the LiveView terminates.
  """
  @spec teardown(Socket.t()) :: :ok
  def teardown(socket) do
    _teardown_connection_monitor(socket)
    _teardown_spatial(socket)
    _ = _teardown_all_timers(socket)
    _teardown_batch_tasks(socket)
    :ok
  end

  @doc """
  Update the spatial viewport bounds for an existing subscription.
  """
  @spec update_viewport(Socket.t(), map()) :: :ok | nil
  def update_viewport(socket, map_bounds) do
    if socket.assigns[:spatial_client_id] do
      case ViewportSubscription.update_viewport(socket.assigns.spatial_client_id, map_bounds, resubscribe: true) do
        :ok ->
          :ok

        {:error, reason} ->
          Logger.warning("Spatial viewport update failed: #{inspect(reason)}")
      end
    end
  end

  # --- Private helpers ---

  defp do_setup(socket, _initial_bounds, false), do: socket

  defp do_setup(socket, initial_bounds, true) do
    cluster? = Application.get_env(:aprsme, :cluster_enabled, false)

    # A draining node still serves the views that land on it: the user sees the
    # notice, and the map works. (There is no client-side redirect to somewhere
    # less loaded, and with a single replica it would come straight back here.)
    draining? = cluster? and not Aprsme.ConnectionMonitor.accepting_connections?()

    socket =
      if draining? do
        put_flash(socket, :info, "This server is currently at capacity. Please try again in a moment.")
      else
        socket
      end

    # Generate a unique client ID for this LiveView instance
    client_id = ViewportSubscription.mint_client_id("liveview_")

    # Draining views are not counted against the node, and unregister_connection
    # in teardown mirrors that.
    _ =
      if cluster? and not draining? do
        _ = Aprsme.ConnectionMonitor.register_connection()
        # Subscribe to drain events for this node
        PubSub.subscribe(Aprsme.PubSub, "connection:drain:#{Node.self()}")
      end

    cleanup_timer = Process.send_after(self(), :cleanup_old_packets, 60_000)

    # The client id is assigned even when registration fails: update_viewport/2
    # retries registration (and the topic subscription) on the next viewport
    # change instead of leaving the view without live packets for good.
    socket =
      case ViewportSubscription.subscribe_viewport(socket, client_id, initial_bounds, :spatial_client_id) do
        {:ok, socket} ->
          socket

        {:error, reason, socket} ->
          Logger.warning("Spatial registration failed: #{inspect(reason)}")
          assign(socket, :spatial_client_id, client_id)
      end

    assign(socket,
      connection_draining: draining?,
      cleanup_timer: cleanup_timer
    )
  end

  defp _teardown_connection_monitor(socket) do
    _ =
      if Application.get_env(:aprsme, :cluster_enabled, false) and
           not socket.assigns[:connection_draining] do
        Aprsme.ConnectionMonitor.unregister_connection()
      end
  end

  defp _teardown_spatial(socket) do
    _ =
      if socket.assigns[:spatial_client_id] do
        Aprsme.SpatialPubSub.unregister_client(socket.assigns.spatial_client_id)
      end
  end

  defp _teardown_all_timers(socket) do
    _ = cancel_if_exists(socket.assigns[:buffer_timer])
    _ = cancel_if_exists(socket.assigns[:low_zoom_refresh_timer])
    _ = cancel_if_exists(socket.assigns[:bounds_update_timer])
    _ = cancel_if_exists(socket.assigns[:hover_end_timer])
    _ = cancel_if_exists(socket.assigns[:cleanup_timer])
  end

  defp cancel_if_exists(nil), do: :ok
  defp cancel_if_exists(timer_ref), do: Process.cancel_timer(timer_ref)

  defp _teardown_batch_tasks(socket) do
    _ =
      if socket.assigns[:pending_batch_tasks] do
        Enum.each(socket.assigns.pending_batch_tasks, &Process.cancel_timer/1)
      end
  end
end
