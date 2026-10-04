defmodule Aprsme.RateLimiterTest do
  use ExUnit.Case, async: true

  alias Aprsme.RateLimiter

  describe "bucket_ip/1" do
    test "passes IPv4 tuples through whole" do
      assert RateLimiter.bucket_ip({10, 1, 2, 3}) == "10.1.2.3"
      assert RateLimiter.bucket_ip("10.1.2.3") == "10.1.2.3"
    end

    test "masks IPv6 to its /64 prefix so address rotation shares one bucket" do
      a = {0x2001, 0x0DB8, 0xABCD, 0x1234, 0, 0, 0, 1}
      b = {0x2001, 0x0DB8, 0xABCD, 0x1234, 0x5678, 0x9ABC, 0xDEF0, 0x1113}

      assert RateLimiter.bucket_ip(a) == RateLimiter.bucket_ip(b)
      assert RateLimiter.bucket_ip(a) == "2001:db8:abcd:1234::"
    end

    test "collapses IPv4-mapped IPv6 back to its IPv4 form" do
      mapped = {0, 0, 0, 0, 0, 0xFFFF, 0x0A01, 0x0203}

      assert RateLimiter.bucket_ip(mapped) == "10.1.2.3"
    end

    test "keeps non-IP binaries as-is" do
      assert RateLimiter.bucket_ip("not-an-ip") == "not-an-ip"
    end

    test "nil and other values map to a single unknown bucket" do
      assert RateLimiter.bucket_ip(nil) == "unknown"
      assert RateLimiter.bucket_ip(:whatever) == "unknown"
    end
  end
end
