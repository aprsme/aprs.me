defmodule Aprsme.Support.FakeSensitiveStruct do
  @moduledoc """
  Test fixture: a struct with a field matching one of LogSanitizer's sensitive keys.
  Used to verify that non-exception structs get converted to maps and redacted.
  """
  defstruct [:password, :name]
end
