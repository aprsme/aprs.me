defmodule Aprsme.ErrorNotifierTest do
  # async: false — mutates the global :env application env and swaps the Aprsme.Mailer
  # adapter, which every concurrent test shares.
  use Aprsme.DataCase, async: false

  import Swoosh.TestAssertions

  alias ErrorTracker.Occurrence
  alias ErrorTracker.Stacktrace
  alias ErrorTracker.Stacktrace.Line
  alias Swoosh.Adapters.Test

  setup do
    original_env = Application.get_env(:aprsme, :env)
    original_mailer = Application.get_env(:aprsme, Aprsme.Mailer)

    Application.put_env(:aprsme, Aprsme.Mailer, adapter: Test)

    on_exit(fn ->
      Application.put_env(:aprsme, :env, original_env)
      Application.put_env(:aprsme, Aprsme.Mailer, original_mailer)
    end)

    :ok
  end

  # Emits the event ErrorTracker really emits for a never-before-seen error
  # (ErrorTracker.Telemetry.new_error/2). The handler is attached at app boot,
  # so this exercises the real subscription, not a direct function call.
  defp emit_new_error(lines) do
    occurrence = %Occurrence{
      error_id: 123,
      reason: "RuntimeError: Something went wrong",
      context: %{"live_view.view" => "AprsmeWeb.MapLive.Index", "request.path" => "/map"},
      stacktrace: %Stacktrace{lines: lines}
    }

    :telemetry.execute(
      [:error_tracker, :error, :new],
      %{system_time: System.system_time()},
      %{error: %ErrorTracker.Error{id: 123}, occurrence: occurrence}
    )
  end

  test "a new error in production sends one alert email" do
    Application.put_env(:aprsme, :env, :prod)

    emit_new_error([
      %Line{
        module: "Aprsme.SomeModule",
        function: "some_function",
        arity: 2,
        file: "lib/aprsme/some_module.ex",
        line: 42
      }
    ])

    assert_email_sent(fn email ->
      assert email.to == [{"", "graham@mcintire.me"}]
      assert email.subject =~ "Something went wrong"
      assert email.subject =~ "lib/aprsme/some_module.ex"
      assert email.subject =~ "42"
      assert email.html_body =~ "RuntimeError: Something went wrong"
      assert email.html_body =~ "Aprsme.SomeModule.some_function"
      assert email.html_body =~ "https://aprs.me/errors/123"
    end)
  end

  test "the alert names the failing LiveView and the request path from the occurrence context" do
    Application.put_env(:aprsme, :env, :prod)

    emit_new_error([])

    assert_email_sent(fn email ->
      assert email.html_body =~ "AprsmeWeb.MapLive.Index"
      assert email.html_body =~ "/map"
    end)
  end

  test "a non-test mailer sends the alert from a background task" do
    Application.put_env(:aprsme, :env, :prod)
    Application.put_env(:aprsme, Aprsme.Mailer, adapter: Swoosh.Adapters.Logger)

    test_pid = self()
    handler_id = "error-notifier-test-#{System.unique_integer([:positive])}"

    :telemetry.attach(
      handler_id,
      [:swoosh, :deliver, :stop],
      fn _event, _measurements, metadata, _config -> send(test_pid, {:delivered, self(), metadata.mailer}) end,
      nil
    )

    on_exit(fn -> :telemetry.detach(handler_id) end)

    ExUnit.CaptureLog.capture_log(fn ->
      emit_new_error([])

      assert_receive {:delivered, sender, Aprsme.Mailer}, 1_000
      refute sender == test_pid
    end)
  end

  test "an occurrence of an already-known error sends nothing" do
    Application.put_env(:aprsme, :env, :prod)

    # ErrorTracker emits only [:occurrence, :new] for repeats; the notifier
    # must not react to it.
    :telemetry.execute(
      [:error_tracker, :occurrence, :new],
      %{system_time: System.system_time()},
      %{occurrence: %Occurrence{error_id: 123, reason: "boom", context: %{}}, muted: false}
    )

    assert_no_email_sent()
  end

  test "no email outside production" do
    for env <- [:dev, :test] do
      Application.put_env(:aprsme, :env, env)
      emit_new_error([])
    end

    assert_no_email_sent()
  end

  test "missing stacktrace lines are tolerated" do
    Application.put_env(:aprsme, :env, :prod)

    emit_new_error([])

    assert_email_sent(fn email ->
      assert email.subject =~ "unknown_file"
      assert email.html_body =~ "Unknown location"
    end)
  end

  describe "driven by the real ErrorTracker" do
    setup do
      original = Application.get_env(:error_tracker, :enabled)
      Application.put_env(:error_tracker, :enabled, true)
      on_exit(fn -> Application.put_env(:error_tracker, :enabled, original) end)
      :ok
    end

    test "a new error emails once; the same error again emails nothing more" do
      Application.put_env(:aprsme, :env, :prod)

      exception = %RuntimeError{message: "notifier-integration-#{System.unique_integer([:positive])}"}
      stacktrace = [{Aprsme.SomeModule, :some_function, 2, [file: ~c"lib/aprsme/some_module.ex", line: 42]}]

      ErrorTracker.report(exception, stacktrace)
      assert_email_sent(fn email -> assert email.subject =~ "notifier-integration" end)

      ErrorTracker.report(exception, stacktrace)
      assert_no_email_sent()
    end
  end
end
