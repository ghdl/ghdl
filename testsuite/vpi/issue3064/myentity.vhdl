entity myentity is
end myentity;

architecture arch of myentity is
  signal clk : bit := '0';
begin
  clk <= not clk after 1 us;

  process
  begin
    wait for 2500 ns;
    report "simulation not finished" severity failure;
    wait;
  end process;
end arch;
