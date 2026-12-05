defmodule Aprsme.ErrorHandlerTest do
  use ExUnit.Case, async: true

  import ExUnit.CaptureLog

  alias Aprsme.ErrorHandler

  # ── helpers to build error structs without hitting complex exception/1 ──

  defp cast_error(message \\ "cannot cast value") do
    %Ecto.Query.CastError{type: :string, value: 42, message: message}
  end

  defp constraint_error(constraint \\ "users_email_index") do
    %Ecto.ConstraintError{type: :unique, constraint: constraint, message: "constraint error"}
  end

  defp postgrex_unique_violation do
    %Postgrex.Error{postgres: %{code: :unique_violation}, message: nil, connection_id: nil}
  end

  defp db_connection_error do
    %DBConnection.ConnectionError{message: "connection refused", severity: :error, reason: :error}
  end

  defp query_error(message \\ "invalid query") do
    %Ecto.QueryError{message: message}
  end

  defp transport_error(reason) do
    %Req.TransportError{reason: reason}
  end

  # handle_database_error/2 and handle_network_error/3 are private; they are
  # reached through with_error_handling/2, which rescues and categorizes.

  describe "with_error_handling/2 database error categorization" do
    test "CastError returns {:error, :invalid_data}" do
      assert {:error, :invalid_data} =
               ErrorHandler.with_error_handling(fn -> raise cast_error() end)
    end

    test "ConstraintError returns {:error, :constraint_violation}" do
      assert {:error, :constraint_violation} =
               ErrorHandler.with_error_handling(fn -> raise constraint_error() end)
    end

    test "Postgrex.Error with unique_violation returns {:error, :duplicate_record}" do
      assert {:error, :duplicate_record} =
               ErrorHandler.with_error_handling(fn -> raise postgrex_unique_violation() end)
    end

    test "DBConnection.ConnectionError returns {:error, :database_unavailable}" do
      assert {:error, :database_unavailable} =
               ErrorHandler.with_error_handling(fn -> raise db_connection_error() end)
    end

    test "Ecto.QueryError returns {:error, :query_failed}" do
      assert {:error, :query_failed} =
               ErrorHandler.with_error_handling(fn -> raise query_error() end)
    end

    test "passes context through" do
      assert {:error, :invalid_data} =
               ErrorHandler.with_error_handling(fn -> raise cast_error() end,
                 context: %{table: "users"}
               )
    end
  end

  describe "with_error_handling/2 network error categorization" do
    test "Req.TransportError with :timeout returns {:error, :timeout}" do
      assert {:error, :timeout} =
               ErrorHandler.with_error_handling(fn -> raise transport_error(:timeout) end)
    end

    test "Req.TransportError with :econnrefused returns {:error, :service_unavailable}" do
      assert {:error, :service_unavailable} =
               ErrorHandler.with_error_handling(fn -> raise transport_error(:econnrefused) end)
    end

    test "Req.TransportError with other reason returns {:error, :network_error}" do
      assert {:error, :network_error} =
               ErrorHandler.with_error_handling(fn -> raise transport_error(:nxdomain) end)
    end

    test "passes context through" do
      assert {:error, :timeout} =
               ErrorHandler.with_error_handling(fn -> raise transport_error(:timeout) end,
                 context: %{attempt: 1}
               )
    end
  end

  # ── with_error_handling/2 ──

  describe "with_error_handling/2" do
    test "success path returns {:ok, value}" do
      assert {:ok, 42} = ErrorHandler.with_error_handling(fn -> 42 end)
    end

    test "success path returns {:ok, value} for complex results" do
      assert {:ok, %{key: "value"}} = ErrorHandler.with_error_handling(fn -> %{key: "value"} end)
    end

    test "raise with no retries goes to categorize_and_handle_error" do
      result =
        ErrorHandler.with_error_handling(fn ->
          raise RuntimeError, "boom"
        end)

      assert {:error, :unknown_error} = result
    end

    test "raise with retries retries before failing" do
      {:ok, counter} = Agent.start_link(fn -> 0 end)

      result =
        ErrorHandler.with_error_handling(
          fn ->
            count = Agent.get_and_update(counter, fn n -> {n, n + 1} end)

            if count < 2 do
              raise RuntimeError, "boom"
            end

            :success
          end,
          max_retries: 2,
          retry_delay: 1
        )

      assert {:ok, :success} = result

      final_count = Agent.get(counter, & &1)
      assert final_count == 3

      Agent.stop(counter)
    end

    test "raise with retries exhausted calls categorize_and_handle_error" do
      {:ok, counter} = Agent.start_link(fn -> 0 end)

      result =
        ErrorHandler.with_error_handling(
          fn ->
            Agent.update(counter, &(&1 + 1))
            raise RuntimeError, "always fails"
          end,
          max_retries: 2,
          retry_delay: 1
        )

      assert {:error, :unknown_error} = result

      # Initial attempt + 2 retries = 3 total calls
      final_count = Agent.get(counter, & &1)
      assert final_count == 3

      Agent.stop(counter)
    end

    test "throw path returns {:error, :unexpected_error}" do
      result =
        ErrorHandler.with_error_handling(fn ->
          throw(:something_bad)
        end)

      assert {:error, :unexpected_error} = result
    end

    test "CastError is categorized as a database error" do
      assert {:error, _} =
               ErrorHandler.with_error_handling(fn ->
                 raise Ecto.CastError, type: :integer, value: "x", message: "invalid cast"
               end)
    end

    test "Ecto.ConstraintError is categorized as a database error" do
      assert {:error, _} =
               ErrorHandler.with_error_handling(fn ->
                 raise Ecto.ConstraintError,
                   type: :unique,
                   constraint: "x",
                   action: :insert,
                   changeset: nil,
                   message: "violation"
               end)
    end

    test "Ecto.QueryError is categorized as a database error" do
      assert {:error, _} =
               ErrorHandler.with_error_handling(fn ->
                 raise Ecto.QueryError, query: "fake", message: "bad query"
               end)
    end

    test "Postgrex.Error is categorized as a database error" do
      assert {:error, _} =
               ErrorHandler.with_error_handling(fn ->
                 raise Postgrex.Error, message: "boom"
               end)
    end

    test "circuit_open RuntimeError is categorized as a network error" do
      assert {:error, _} =
               ErrorHandler.with_error_handling(fn ->
                 raise RuntimeError, "circuit_open"
               end)
    end

    test "timeout RuntimeError is categorized as a network error" do
      assert {:error, _} =
               ErrorHandler.with_error_handling(fn ->
                 raise RuntimeError, "timeout"
               end)
    end

    test "map with reason: :circuit_open is categorized as network error via raise" do
      # Raising a struct that pattern-matches the network_error?/1 map clause.
      defmodule CircuitErr do
        @moduledoc false
        defexception [:reason, message: "circuit_open"]
      end

      assert {:error, _} =
               ErrorHandler.with_error_handling(fn ->
                 raise CircuitErr, reason: :circuit_open
               end)
    end

    test "uncategorized error returns {:error, :unknown_error}" do
      result =
        ErrorHandler.with_error_handling(fn ->
          raise ArgumentError, "nope"
        end)

      assert {:error, :unknown_error} = result
    end

    test "accepts context option" do
      assert {:ok, :fine} =
               ErrorHandler.with_error_handling(fn -> :fine end, context: %{source: "test"})
    end
  end

  # :logger handler callback, used to read structured metadata that capture_log cannot format.
  def log(%{meta: %{retry_info: retry_info}}, %{config: %{test_pid: pid}}), do: send(pid, {:retry_info, retry_info})
  def log(_event, _config), do: :ok

  describe "with_error_handling/2 logging" do
    defp log_for(fun, opts \\ []) do
      capture_log(fn -> ErrorHandler.with_error_handling(fun, opts) end)
    end

    test "logs a database cast error" do
      assert log_for(fn -> raise cast_error() end) =~ "Database cast error - invalid data type"
    end

    test "logs a database connection error" do
      assert log_for(fn -> raise db_connection_error() end) =~ "Database connection error"
    end

    test "logs a refused connection" do
      assert log_for(fn -> raise transport_error(:econnrefused) end) =~ "Connection refused by service"
    end

    test "logs another transport error" do
      assert log_for(fn -> raise transport_error(:nxdomain) end) =~ "Network transport error"
    end

    test "logs a network error that is not a transport error" do
      assert log_for(fn -> raise RuntimeError, "circuit_open" end) =~ "Unexpected network error"
    end

    test "logs an uncategorized error" do
      assert log_for(fn -> raise ArgumentError, "nope" end) =~ "Uncategorized error"
    end

    test "logs a thrown value" do
      assert log_for(fn -> throw(:oops) end) =~ "Unexpected error in operation"
    end

    test "logs each retry with a 1-based attempt number" do
      handler_id = :"retry_probe_#{System.unique_integer([:positive])}"
      :ok = :logger.add_handler(handler_id, __MODULE__, %{config: %{test_pid: self()}})
      on_exit(fn -> :logger.remove_handler(handler_id) end)

      capture_log(fn ->
        ErrorHandler.with_error_handling(fn -> raise RuntimeError, "always fails" end, max_retries: 2, retry_delay: 1)
      end)

      assert_receive {:retry_info, retry_info_1}
      assert_receive {:retry_info, retry_info_2}
      assert retry_info_1[:attempt] == 1
      assert retry_info_2[:attempt] == 2
      assert retry_info_1[:max_retries] == 2
      assert retry_info_1[:delay_ms] == 1
    end

    test "waits retry_delay milliseconds before each retry" do
      started = System.monotonic_time(:millisecond)

      capture_log(fn ->
        ErrorHandler.with_error_handling(fn -> raise RuntimeError, "boom" end, max_retries: 2, retry_delay: 30)
      end)

      assert System.monotonic_time(:millisecond) - started >= 60
    end
  end
end
