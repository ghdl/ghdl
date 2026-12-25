entity tb_init01 is
end tb_init01;

architecture behav of tb_init01 is
  signal clk, c : bit;
  signal o, p, q : bit_vector (3 downto 0);
begin
  dut : entity work.init01
    port map (clk => clk, c => c, o => o, p => p, q => q);

  process
  begin
    for i in 0 to 3 loop
      c <= bit'val (i mod 2);
      wait for 1 ns;
      clk <= '1';
      wait for 1 ns;
      clk <= '0';
      assert o = "0110" severity failure;
      assert p = "100" & c severity failure;
      assert q = "1010" severity failure;
    end loop;
    wait;
  end process;
end behav;
