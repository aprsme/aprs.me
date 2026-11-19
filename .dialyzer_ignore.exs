[
  # Template compilation warnings - these are false positives from Phoenix LiveView template compilation
  # These warnings are due to template compilation and cannot be easily fixed without breaking UI logic
  ~r/lib\/aprsme_web\/live\/info_live\/show\.html\.heex/,
  ~r/lib\/aprsme_web\/live\/weather_live\/callsign_view\.html\.heex/,

  # False positive: Aprs.parse/1 does return {:ok, _} but dialyzer can't see the vendored library types
  {"lib/aprsme/is/is.ex"},

  # False positive: PacketUtils.get_weather_field can return various types including nil
  {"lib/aprsme_web/live/weather_live/callsign_view.ex"},

  # False positive: Ecto.Multi uses opaque internal types — call_without_opaque on Ecto.Multi.update/3
  # is a known dialyzer limitation with Ecto.Multi's opaque MapSet-backed names field
  {"lib/aprsme/accounts.ex", :call_without_opaque},

  # False positive: Gettext uses Expo.PluralForms opaque types internally; Gettext.Plural.plural/2
  # is called with a tuple that satisfies the runtime contract but violates the opaque type spec
  {"lib/aprsme_web/gettext.ex", :call_without_opaque},

  # False positive: to_float/1 has a %Decimal{} clause for completeness but dialyzer infers
  # nil | number() from the call sites in mobile_channel — the clause is defensive dead code
  {"lib/aprsme_web/channels/mobile_channel.ex"},

  # False positive: symbol_table_id is typed as binary() by dialyzer at this call site; the nil
  # guard in the && expression can't match binary(), but the function can receive nil in practice
  {"lib/aprsme_web/live/info_live/show.ex", :guard_fail},

  # False positive: the fallback clauses (matches?/2 and tracking?/1 on nil)
  # are defensive — callers pass only %TrackedCallsign{} today, but the specs
  # allow nil and the clauses guard the contract
  {"lib/aprsme_web/live/shared/tracked_callsign.ex", :pattern_match},

  # Mix.Task PLT limitations: Mix.Task behaviour types and Mix.shell/0 are not
  # available in the dialyzer PLT
  {"lib/mix/tasks/aprsme.user_role.ex"}
]
