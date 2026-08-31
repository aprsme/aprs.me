defmodule AprsmeWeb.LocaleHook do
  @moduledoc """
  LiveView hook for setting locale based on Accept-Language header.
  This ensures that LiveView updates maintain the correct locale.
  """
  import Phoenix.Component

  # Cache supported locales at compile time
  @supported_locales ~w(en es de fr)

  def on_mount(:set_locale, _params, session, socket) do
    # Only set locale in production to allow seeing "xx" placeholders in dev
    locale =
      if Application.get_env(:aprsme, :env) == :prod do
        get_locale_from_session(session) || "en"
      end

    _ =
      if locale do
        Gettext.put_locale(AprsmeWeb.Gettext, locale)
      end

    # The map page is a fixed, non-scrolling viewport, so the layout needs to know.
    map_page = map_page?(socket)

    {:cont, assign(socket, locale: locale, map_page: map_page)}
  end

  defp get_locale_from_session(session) do
    case session do
      %{"locale" => locale} when locale in @supported_locales ->
        locale

      _ ->
        nil
    end
  end

  defp map_page?(%{view: AprsmeWeb.MapLive.Index}), do: true
  defp map_page?(_socket), do: false
end
