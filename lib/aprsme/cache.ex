defmodule Aprsme.Cache do
  @moduledoc """
  Cache abstraction layer using ETS (Erlang Term Storage).
  Provides a unified API for in-memory caching with optional TTL support.

  Entries are stored as `{key, value, expires_at}` tuples where `expires_at`
  is a monotonic time in milliseconds, or `:infinity` for no expiration.
  Expired entries are lazily evicted on read.
  """

  @doc """
  Get a value from cache. Returns `{:ok, nil}` for expired entries.
  """
  def get(cache_name, key) do
    case :ets.lookup(cache_name, key) do
      [{^key, value, :infinity}] ->
        {:ok, value}

      [{^key, value, expires_at}] ->
        if System.monotonic_time(:millisecond) < expires_at do
          {:ok, value}
        else
          :ets.delete(cache_name, key)
          {:ok, nil}
        end

      [{^key, value}] ->
        {:ok, value}

      [] ->
        {:ok, nil}
    end
  rescue
    ArgumentError -> {:error, :no_cache}
  end

  @doc """
  Put a value in cache with optional TTL.

  A `:ttl` of zero or less means "do not cache": nothing is stored and
  `{:ok, false}` is returned. A missing or non-integer `:ttl` stores the
  entry with no expiration.

  ## Options
    * `:ttl` - Time to live in milliseconds. Use `Cache.to_timeout/1` for convenience.
  """
  def put(cache_name, key, value, opts \\ []) do
    case Keyword.get(opts, :ttl) do
      ttl when is_integer(ttl) and ttl <= 0 ->
        {:ok, false}

      ttl ->
        expires_at =
          if is_integer(ttl) do
            System.monotonic_time(:millisecond) + ttl
          else
            :infinity
          end

        :ets.insert(cache_name, {key, value, expires_at})
        {:ok, true}
    end
  rescue
    ArgumentError -> {:error, :no_cache}
  end

  @doc """
  Convert timeout keyword list to milliseconds.
  """
  def to_timeout(opts) do
    Enum.reduce(opts, 0, fn
      {:second, n}, acc -> acc + n * 1000
      {:seconds, n}, acc -> acc + n * 1000
      {:minute, n}, acc -> acc + n * 60 * 1000
      {:minutes, n}, acc -> acc + n * 60 * 1000
      {:hour, n}, acc -> acc + n * 60 * 60 * 1000
      {:hours, n}, acc -> acc + n * 60 * 60 * 1000
      {:day, n}, acc -> acc + n * 24 * 60 * 60 * 1000
      {:days, n}, acc -> acc + n * 24 * 60 * 60 * 1000
      {:millisecond, n}, acc -> acc + n
      {:milliseconds, n}, acc -> acc + n
    end)
  end
end
