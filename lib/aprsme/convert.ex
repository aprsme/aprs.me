defmodule Aprsme.Convert do
  @moduledoc false

  @doc """
  Converts Fahrenheit to Celsius
  """
  def f_to_c(fahrenheit) when is_number(fahrenheit) do
    (fahrenheit - 32) * 5 / 9
  end

  @doc """
  Converts mph to km/h
  """
  def mph_to_kph(mph) when is_number(mph) do
    mph * 1.60934
  end

  @doc """
  Converts km/h to mph
  """
  def kph_to_mph(kph) when is_number(kph) do
    kph / 1.60934
  end

  @doc """
  Converts knots to mph.

  `Aprs.parse/1` reports `speed` in knots for every packet format.
  """
  def knots_to_mph(knots) when is_number(knots) do
    knots * 1.15077945
  end

  @doc """
  Converts knots to km/h.
  """
  def knots_to_kph(knots) when is_number(knots) do
    knots * 1.852
  end

  @doc """
  Converts inches to mm
  """
  def inches_to_mm(inches) when is_number(inches) do
    inches * 25.4
  end
end
