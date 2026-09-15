defmodule AprsmeWeb.Plugs.SetLocale do
  @moduledoc """
  A plug that sets the locale based on the Accept-Language header.
  Falls back to English if the requested locale is not available.
  """
  import Plug.Conn

  def init(opts), do: opts

  def call(conn, _opts) do
    locale = get_locale_from_header(conn) || "en"
    _ = Gettext.put_locale(AprsmeWeb.Gettext, locale)

    # Only rewrite the session when the value actually changes: an
    # unconditional put_session forces a Set-Cookie onto every otherwise
    # cacheable anonymous response.
    if get_session(conn, :locale) == locale do
      # Cookie-free response: aprs.me sits behind Cloudflare, and a shared
      # cache may store it unless told otherwise — but the body is
      # visitor-specific. It is Gettext output, so it varies by
      # Accept-Language, and the LiveView shell embeds per-visitor session
      # data (data-phx-session). `private` keeps the response out of shared
      # caches while the visitor's own browser may still cache it; Vary
      # declares the language key for caches that honor it (Cloudflare
      # ignores non-Accept-Encoding Vary, so `private` is the operative
      # header). Auth pages overwrite this with no-store in their pipeline.
      conn
      |> put_resp_header("cache-control", "private")
      |> put_resp_header("vary", "Accept-Language")
    else
      # Store locale in session for LiveView to access
      put_session(conn, :locale, locale)
    end
  end

  defp get_locale_from_header(conn) do
    conn
    |> get_req_header("accept-language")
    |> extract_locale()
  end

  defp extract_locale([accept_language | _]), do: parse_accept_language(accept_language)
  defp extract_locale(_), do: nil

  defp parse_accept_language(accept_language) do
    accept_language
    |> String.split(",")
    |> Enum.map(&parse_language_tag/1)
    |> Enum.find(&supported_locale?/1)
  end

  defp parse_language_tag(tag) do
    tag
    |> String.trim()
    |> String.split(";")
    |> List.first()
    |> String.split("-")
    |> List.first()
    |> String.downcase()
  end

  defp supported_locale?(locale) do
    locale in ~w(en es fr de)
  end
end
