entity repro is
end entity repro;

architecture sim of repro is
  function f (x : integer := 1) return bit_vector is
  begin
    return "0110";
  end function f;

  --  Overloaded: only the array result can be sliced.
  function g (x : integer) return integer is
  begin
    return x;
  end function g;

  function g (x : integer := 1) return bit_vector is
  begin
    return "0110";
  end function g;
begin
  process
  begin
    --  Slices of the result of a call without actuals.
    assert f (0 to 1) = "01" severity failure;
    assert f (integer range 0 to 1) = "01" severity failure;
    assert g (integer range 2 to 3) = "10" severity failure;
    wait;
  end process;
end architecture sim;
