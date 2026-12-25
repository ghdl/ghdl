entity tb_report02 is
  generic (v : natural := 0);
end;

architecture behav of tb_report02 is
  signal clk, o : bit;
  signal c : natural range 0 to 7;
begin
  dut : entity work.report02 port map (clk, c, o);

  process begin
    for i in 1 to 6 loop
      c <= 0;
      if i = 3 then
        c <= v;
      end if;
      wait for 5 ns;
      clk <= '1';
      wait for 5 ns;
      clk <= '0';
    end loop;
    wait;
  end process;
end;
