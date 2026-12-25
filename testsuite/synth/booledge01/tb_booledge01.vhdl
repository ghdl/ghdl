entity tb_booledge01 is
end;

architecture behav of tb_booledge01 is
  signal clk : boolean := false;
  signal bclk : bit;
  signal d, q, qn, qb : bit;
begin
  dut : entity work.booledge01 port map (clk, bclk, d, q, qn, qb);

  process
  begin
    wait for 1 ns;
    d <= '1';
    wait for 1 ns;
    clk <= true;
    wait for 1 ns;
    assert q = '1' and qn = '0' and qb = '0' severity failure;
    clk <= false;
    wait for 1 ns;
    assert q = '1' and qn = '1' and qb = '0' severity failure;
    d <= '0';
    wait for 1 ns;
    clk <= true;
    wait for 1 ns;
    assert q = '0' and qn = '1' severity failure;
    d <= '1';
    bclk <= '1';
    wait for 1 ns;
    assert q = '0' and qn = '1' and qb = '1' severity failure;
    wait;
  end process;
end;
