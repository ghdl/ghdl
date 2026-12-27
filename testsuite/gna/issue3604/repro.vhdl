entity repro is
end entity repro;

architecture sim of repro is
  signal s : bit_vector (0 to 3) := "0110";
begin
  process
    variable v : integer := 123;
  begin
    --  The attribute has its parameter, so these are slices.
    assert integer'image (v) (1 to 2) = "12" severity failure;
    assert integer'image (v) (integer range 2 to 3) = "23" severity failure;
    assert s'delayed (0 ns) (0 to 1) = "01" severity failure;
    assert s'delayed (0 ns) (integer range 2 to 3) = "10" severity failure;
    wait;
  end process;
end architecture sim;
