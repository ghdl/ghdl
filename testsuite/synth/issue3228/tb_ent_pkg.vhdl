use work.impl.all;

entity tb_ent_pkg is
end;

architecture behav of tb_ent_pkg is
  signal clk : bit;
  signal d, q : my_t;
begin
  dut : entity work.ent_pkg port map (clk, d, q);

  process
    variable v : my_t := "0000";
  begin
    for i in 1 to 10 loop
      d <= v;
      wait for 1 ns;
      clk <= '1';
      wait for 1 ns;
      clk <= '0';
      my_inc (v);
      assert q = v severity failure;
    end loop;
    wait;
  end process;
end;
