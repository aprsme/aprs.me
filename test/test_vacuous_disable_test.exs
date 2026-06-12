defmodule TestVacuousDisable do
  @moduledoc false
  use ExUnit.Case, async: true

  # credo:disable-for-next-line Jump.CredoChecks.VacuousTest
  test "this should be disabled" do
    result = %{a: 1}
    assert result.a == 1
  end

  # credo:disable-for-next-line Jump.CredoChecks.VacuousTest
  test "this should also be disabled" do
    result = %{a: 1}
    assert result.a == 1
  end
end
