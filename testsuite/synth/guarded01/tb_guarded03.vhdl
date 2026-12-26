entity tb_guarded03 is
end tb_guarded03;

architecture behav of tb_guarded03 is
  signal clk, en, d, r, s, t : bit;
begin
  dut : entity work.guarded03
    port map (clk, en, d, r, s, t);

  process
    procedure pulse is
    begin
      wait for 1 ns;
      clk <= '1';
      wait for 1 ns;
      clk <= '0';
      wait for 1 ns;
    end pulse;
  begin
    pulse;
    assert r = '0' and s = '0' and t = '0' severity failure;
    d <= '1';
    pulse;
    assert r = '0' and s = '1' and t = '1' severity failure;
    en <= '1';
    pulse;
    assert r = '1' and s = '0' and t = '1' severity failure;
    en <= '0';
    pulse;
    assert r = '0' and s = '1' and t = '0' severity failure;
    wait;
  end process;
end behav;
