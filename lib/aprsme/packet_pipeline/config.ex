defmodule Aprsme.PacketPipeline.Config do
  @moduledoc """
  Single resolver for `:packet_pipeline` configuration.

  Every pipeline component (supervisor, consumer, producer) reads its tuning
  values through `resolve/1`, which applies the same precedence everywhere:

      explicit opts  >  Application env `:packet_pipeline`  >  built-in defaults

  `resolve/1` returns a keyword list; `get/2` reads one key back out.
  """

  @defaults [
    max_buffer_size: 1000,
    batch_size: 100,
    batch_timeout: 1000,
    max_demand: 250,
    num_consumers: 3,
    high_water_ratio: 0.8,
    low_water_ratio: 0.3,
    max_batch_size: 1000
  ]

  @doc """
  Resolves the effective pipeline config.

  `opts` is the caller's own option list (a supervisor child's start args, a
  test's init opts); keys present there win over the application env.
  """
  def resolve(opts \\ []) do
    env = Application.get_env(:aprsme, :packet_pipeline, [])

    resolved =
      Enum.map(@defaults, fn {key, default} ->
        {key, Keyword.get(opts, key, Keyword.get(env, key, default))}
      end)

    # Keep option keys the defaults don't cover (e.g. `packet_pipeline`,
    # `subscribe_to`, `cluster_active`) so callers can still read them back.
    extra = Keyword.drop(opts, Keyword.keys(@defaults))
    Keyword.merge(resolved, extra)
  end

  def get(config, key, default \\ nil) do
    Keyword.get(config, key, default)
  end
end
