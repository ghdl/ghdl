entity delayed01 is end;
architecture a of delayed01 is
  signal s : natural := 7;
  signal d0 : natural := 7;  --  Models of s'delayed (T).
  signal d1 : natural := 7;
  signal n0, m0, n1, m1 : natural := 0;
begin
  d0 <= transport s after 0 ns;
  d1 <= transport s after 1 ns;
  process (d0) begin n0 <= n0 + 1; end process;
  process (s'delayed) begin
    m0 <= m0 + 1;
    assert s'delayed = d0 report "delayed" severity failure;
  end process;
  process (d1) begin n1 <= n1 + 1; end process;
  process (s'delayed (1 ns)) begin
    m1 <= m1 + 1;
    assert s'delayed (1 ns) = d1 report "delayed 1ns" severity failure;
  end process;
  process begin
    s <= 1;
    wait for 0 ns; s <= 2;
    wait for 0 ns; s <= 3;
    wait for 0 ns; wait for 0 ns; s <= 4;
    wait for 1 ns; s <= 5;
    wait for 0 ns; s <= 6;
    wait for 0 ns; wait for 0 ns; s <= 8;
    wait for 500 ps; s <= 9;
    wait for 500 ps; s <= 10;
    wait for 0 ns; s <= 9;
    wait for 5 ns;
    assert n0 = m0 and n1 = m1 report natural'image (n0) & natural'image (m0) & natural'image (n1) & natural'image (m1) severity failure;
    assert n0 = 11 severity failure;
    wait;
  end process;
end;
