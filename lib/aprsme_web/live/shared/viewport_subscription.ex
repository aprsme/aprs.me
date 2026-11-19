defmodule AprsmeWeb.Live.Shared.ViewportSubscription do
  @moduledoc """
  The SpatialPubSub + Phoenix.PubSub subscription lifecycle shared by the map
  LiveView and the mobile channel.

  Every consumer runs the same four steps: mint a client id, register with
  `Aprsme.SpatialPubSub` (`register_viewport/2` for a geographic filter or
  `register_unbounded/1` for a callsign filter), subscribe the owning process
  to the derived `"spatial:subscriber:<id>"` topic, and release both halves on
  teardown. The `:not_registered` recovery path — SpatialPubSub restarted and
  forgot the client — re-registers WITHOUT re-subscribing where the topic
  subscription is still live, or re-subscribes where it was torn down first.

  Callers own their assigns; this module owns only the protocol. Socket
  arguments are `Phoenix.LiveView.Socket` or `Phoenix.Socket` channel sockets —
  both respond to `assign/3`.
  """

  alias Phoenix.LiveView.Socket
  alias Phoenix.PubSub

  # `Phoenix.Component.assign/3` only accepts LiveView/LiveComponent sockets —
  # the mobile channel passes a plain `%Phoenix.Socket{}`. Both structs carry
  # an `:assigns` map, so update it directly.
  defp put_assign(%{assigns: assigns} = socket, key, value) do
    %{socket | assigns: Map.put(assigns, key, value)}
  end

  @doc """
  Register `bounds` for `client_id` and subscribe the caller to its topic.

  Returns `{:ok, socket}` with the client id assigned, or
  `{:error, reason, socket}` on registration failure. The caller decides
  which assign holds the id.
  """
  @spec subscribe_viewport(Socket.t() | struct(), String.t(), map(), atom()) ::
          {:ok, Socket.t() | struct()} | {:error, term(), Socket.t() | struct()}
  def subscribe_viewport(socket, client_id, bounds, id_assign) do
    case Aprsme.SpatialPubSub.register_viewport(client_id, bounds) do
      {:ok, topic} ->
        :ok = PubSub.subscribe(Aprsme.PubSub, topic)
        {:ok, put_assign(socket, id_assign, client_id)}

      {:error, reason} ->
        {:error, reason, socket}
    end
  end

  @doc """
  Register an unbounded (every positioned packet) subscription — the callsign
  variant — for `client_id` and subscribe the caller to its topic.

  Returns `{:ok, socket}` or `{:error, reason, socket}`.
  """
  @spec subscribe_unbounded(Socket.t() | struct(), String.t(), atom(), atom()) ::
          {:ok, Socket.t() | struct()} | {:error, term(), Socket.t() | struct()}
  def subscribe_unbounded(socket, client_id, id_assign, active_assign) do
    case Aprsme.SpatialPubSub.register_unbounded(client_id) do
      {:ok, topic} ->
        :ok = PubSub.subscribe(Aprsme.PubSub, topic)

        {:ok,
         socket
         |> put_assign(id_assign, client_id)
         |> put_assign(active_assign, true)}

      {:error, reason} ->
        {:error, reason, socket}
    end
  end

  @doc """
  Update a registered viewport's bounds, recovering from a lost registration.

  `:not_registered` means SpatialPubSub restarted. Whether re-subscribing is
  needed depends on the consumer: the map LiveView can hold a client id whose
  PubSub subscription was never created (its initial registration may have
  failed), so it passes `resubscribe: true` — unsubscribe-then-subscribe the
  derived topic, which is idempotent when the subscription already exists.
  The mobile channel subscribes during setup and keeps that subscription
  across re-registers, so it passes `false` to keep the existing one.

  Returns `:ok`, `{:error, reason}`, or `{:error, :invalid_bounds}`.
  """
  @spec update_viewport(String.t(), map(), keyword()) :: :ok | {:error, term()}
  def update_viewport(client_id, bounds, opts \\ []) do
    case Aprsme.SpatialPubSub.update_viewport(client_id, bounds) do
      :ok ->
        :ok

      {:error, :not_registered} ->
        re_register_viewport(client_id, bounds, opts)

      {:error, reason} ->
        {:error, reason}
    end
  end

  @doc """
  Re-register a forgotten client with `bounds` after SpatialPubSub restart.

  See `update_viewport/3` for the `resubscribe` option.
  """
  @spec re_register_viewport(String.t(), map(), keyword()) :: :ok | {:error, term()}
  def re_register_viewport(client_id, bounds, opts \\ []) do
    case Aprsme.SpatialPubSub.register_viewport(client_id, bounds) do
      {:ok, topic} ->
        maybe_resubscribe(topic, Keyword.get(opts, :resubscribe, false))
        :ok

      {:error, reason} ->
        {:error, reason}
    end
  end

  @doc """
  Release a viewport subscription: unregister from SpatialPubSub and
  unsubscribe the caller's topic. No-op when `client_id` is nil.

  Returns the socket with `client_id`'s assign cleared when `clear_assign`
  is given; pass the assign name the consumer uses (`:spatial_client_id`,
  `:client_id`, …) or `nil` to leave assigns alone.
  """
  @spec release_viewport(Socket.t() | struct(), String.t() | nil, atom() | nil) ::
          Socket.t() | struct()
  def release_viewport(socket, client_id, clear_assign \\ nil)

  def release_viewport(socket, nil, _clear_assign), do: socket

  def release_viewport(socket, client_id, clear_assign) do
    Aprsme.SpatialPubSub.unregister_client(client_id)
    PubSub.unsubscribe(Aprsme.PubSub, subscriber_topic(client_id))

    if clear_assign, do: put_assign(socket, clear_assign, nil), else: socket
  end

  @doc """
  Release an unbounded callsign subscription. No-op unless `active?` is true.
  Clears both the id assign and the active flag when their names are given.
  """
  @spec release_unbounded(Socket.t() | struct(), boolean(), String.t() | nil, atom() | nil, atom() | nil) ::
          Socket.t() | struct()
  def release_unbounded(socket, active?, client_id, id_assign \\ nil, active_assign \\ nil)

  def release_unbounded(socket, false, _client_id, _id_assign, _active_assign), do: socket

  def release_unbounded(socket, true, client_id, id_assign, active_assign) do
    Aprsme.SpatialPubSub.unregister_client(client_id)
    PubSub.unsubscribe(Aprsme.PubSub, subscriber_topic(client_id))

    socket =
      if id_assign, do: put_assign(socket, id_assign, nil), else: socket

    if active_assign, do: put_assign(socket, active_assign, false), else: socket
  end

  @doc "The SpatialPubSub subscriber topic for `client_id`."
  @spec subscriber_topic(String.t()) :: String.t()
  def subscriber_topic(client_id), do: "spatial:subscriber:#{client_id}"

  @doc "Mint a unique viewport client id with `prefix`."
  @spec mint_client_id(String.t()) :: String.t()
  def mint_client_id(prefix), do: "#{prefix}#{System.unique_integer([:positive])}"

  # --- Private ----------------------------------------------------------------

  # The map LiveView may hold a client id whose PubSub subscription was never
  # created — subscribe_viewport assigns the id even when registration fails,
  # and this :not_registered branch is the only repair — so it passes
  # resubscribe: true. The mobile channel subscribes during setup and keeps
  # that subscription across re-registers, so it passes false.
  defp maybe_resubscribe(topic, true) do
    :ok = PubSub.unsubscribe(Aprsme.PubSub, topic)
    _ = PubSub.subscribe(Aprsme.PubSub, topic)
    :ok
  end

  defp maybe_resubscribe(_topic, false), do: :ok
end
