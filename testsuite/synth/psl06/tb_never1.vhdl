entity tb_never1 is
end tb_never1;

architecture behav of tb_never1 is
  signal clk : bit;
  signal a, b : boolean := false;
  signal c : boolean := true;
begin
  dut : entity work.never1
    port map (clk => clk, a => a, b => b, c => c);

  --  A is false at the first cycle, so the never property is not started.
  process
  begin
    for i in 0 to 7 loop
      wait for 5 ns;
      clk <= '1';
      wait for 5 ns;
      clk <= '0';
      b <= i > 2;
    end loop;
    wait;
  end process;
end behav;
