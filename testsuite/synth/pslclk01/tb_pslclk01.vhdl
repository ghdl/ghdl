entity tb_pslclk01 is end;
architecture behav of tb_pslclk01 is
  signal clk, clk2, b, c1, c2 : bit;
begin
  dut : entity work.pslclk01 port map (clk, clk2, b, c1, c2);
  clk <= not clk after 5 ns when now < 1000 ns;
  clk2 <= not clk2 after 7 ns when now < 1000 ns;
  process (clk2) begin
    if clk2'event and clk2 = '1' then c1 <= b; c2 <= c1; end if;
  end process;
  process begin
    for i in 0 to 90 loop
      b <= bit'val ((i * i / 5) mod 2); wait until clk = '1';
    end loop;
    wait;
  end process;
end;
