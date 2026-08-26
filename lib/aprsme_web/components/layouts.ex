defmodule AprsmeWeb.Layouts do
  @moduledoc false
  use AprsmeWeb, :html

  embed_templates "layouts/*"

  def body_class(_assigns) do
    ["bg-white dark:bg-gray-900 text-gray-900 dark:text-white antialiased"]
  end

  @doc """
  Returns the BCP 47 language tag for the active Gettext locale, for `<html lang>`.

  The root layout is rendered once per full page load, after
  `AprsmeWeb.Plugs.SetLocale` has run in the `:browser` pipeline, so the process
  locale is already correct here. LiveView patch navigation never re-renders the
  root layout and the locale is per-session, so nothing needs to update it later.
  """
  def html_lang do
    locale = AprsmeWeb.Gettext |> Gettext.get_locale() |> to_string() |> String.trim()

    if locale == "", do: "en", else: locale
  end
end
