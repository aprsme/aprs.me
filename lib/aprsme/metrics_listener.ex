defmodule Aprsme.MetricsListener do
  @moduledoc """
  Runs the Prometheus scrape endpoint on a listener separate from the public web endpoint.

  A bind failure is non-fatal because losing observability must not take the site down. The
  failure is logged and the child returns `:ignore`; the listener is retried on the next
  application start after its configuration is corrected.
  """

  require Logger

  @doc false
  def child_spec(opts) do
    %{
      id: __MODULE__,
      start: {__MODULE__, :start_link, [opts]},
      type: :supervisor,
      restart: :permanent
    }
  end

  @doc false
  def start_link(opts) do
    case listener_address(opts) do
      {:ok, ip, port} ->
        bandit_opts = [
          plug: {PromEx.Plug, prom_ex_module: Aprsme.PromEx},
          scheme: :http,
          ip: ip,
          port: port,
          display_plug: Aprsme.PromEx
        ]

        case Bandit.start_link(bandit_opts) do
          {:ok, pid} ->
            {:ok, pid}

          {:error, reason} ->
            Logger.error(
              "Prometheus metrics listener could not bind #{format_address(ip)}:#{port} " <>
                "(#{inspect(reason)}) - metrics are unavailable on this node"
            )

            :ignore
        end

      {:error, reason} ->
        Logger.warning("Ignoring invalid metrics server configuration: #{reason}")
        :ignore
    end
  end

  defp listener_address(opts) when is_list(opts) do
    ip = Keyword.get(opts, :ip)
    port = Keyword.get(opts, :port)

    cond do
      not valid_ip?(ip) -> {:error, ":ip must be an IPv4 or IPv6 address tuple"}
      not is_integer(port) or port not in 1..65_535 -> {:error, ":port must be an integer from 1 through 65535"}
      true -> {:ok, ip, port}
    end
  end

  defp listener_address(_opts), do: {:error, "expected a keyword list"}

  defp valid_ip?(ip) when is_tuple(ip) do
    match?(address when is_list(address), :inet.ntoa(ip))
  end

  defp valid_ip?(_ip), do: false

  defp format_address(ip), do: ip |> :inet.ntoa() |> to_string()
end
