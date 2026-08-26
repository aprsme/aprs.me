defmodule AprsmeWeb.CurrentPathHook do
  @moduledoc """
  LiveView hook that tracks the current request path in the `:current_path` assign.

  Navigation components use it to mark the active link with `aria-current="page"`.
  """
  import Phoenix.Component
  import Phoenix.LiveView

  def on_mount(:set_current_path, _params, _session, socket) do
    {:cont,
     socket
     |> assign_new(:current_path, fn -> nil end)
     |> attach_hook(:set_current_path, :handle_params, &set_current_path/3)}
  end

  defp set_current_path(_params, uri, socket) do
    {:cont, assign(socket, :current_path, URI.parse(uri).path)}
  end
end
