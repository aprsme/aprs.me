defmodule AprsmeWeb.GettextTranslationsTest do
  use ExUnit.Case, async: true
  use Gettext, backend: AprsmeWeb.Gettext

  # Gettext serves `#, fuzzy` entries at runtime, so a stale guess ships as a
  # real translation.
  for locale <- ~w(de es fr) do
    test "#{locale}: unit-bearing weather labels keep their %{unit} binding" do
      Gettext.with_locale(AprsmeWeb.Gettext, unquote(locale), fn ->
        for label <- [
              gettext("Temperature (%{unit})", unit: "°C"),
              gettext("Dew Point (%{unit})", unit: "°C"),
              gettext("Wind Speed (%{unit})", unit: "km/h"),
              gettext("Wind Gust (%{unit})", unit: "km/h")
            ] do
          assert label =~ ~r/\((°C|km\/h)\)/
          refute label =~ "°F"
          refute label =~ "mph"
        end
      end)
    end
  end

  test "German no longer calls the login link an ID or First Heard 'last heard'" do
    Gettext.with_locale(AprsmeWeb.Gettext, "de", fn ->
      assert gettext("Log in") == "Anmelden"
      assert gettext("First Heard") == "Zuerst gehört"
    end)
  end
end
