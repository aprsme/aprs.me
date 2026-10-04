defmodule Aprsme.RateLimiter do
  @moduledoc """
  Rate limiter module using Hammer 7.0
  """
  use Hammer, backend: :ets

  @doc """
  Normalizes a client IP for use in per-source rate-limit bucket keys.

  IPv6 addresses are masked to their /64 prefix: a host normally controls its
  whole /64, so keying on the full address lets it rotate through a fresh
  bucket per request and defeats every per-IP limit. IPv4 (and IPv4-mapped
  IPv6) addresses are kept whole.
  """
  @spec bucket_ip(:inet.ip_address() | String.t() | any()) :: String.t()
  def bucket_ip(ip) when is_tuple(ip) do
    ip |> mask_v6() |> :inet.ntoa() |> to_string()
  end

  def bucket_ip(ip) when is_binary(ip) do
    case :inet.parse_address(String.to_charlist(ip)) do
      {:ok, parsed} -> bucket_ip(parsed)
      {:error, _} -> ip
    end
  end

  def bucket_ip(_), do: "unknown"

  # IPv4-mapped IPv6 (::ffff:a.b.c.d) collapses back to its IPv4 form instead
  # of sharing a single masked bucket with every other mapped address.
  defp mask_v6({0, 0, 0, 0, 0, 0xFFFF, g, h}) do
    {Bitwise.bsr(g, 8), Bitwise.band(g, 0xFF), Bitwise.bsr(h, 8), Bitwise.band(h, 0xFF)}
  end

  defp mask_v6({a, b, c, d, _, _, _, _}), do: {a, b, c, d, 0, 0, 0, 0}
  defp mask_v6(ip), do: ip
end
