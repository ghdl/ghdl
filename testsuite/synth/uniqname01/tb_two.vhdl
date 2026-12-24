entity tb_two is
end tb_two;

architecture behav of tb_two is
  signal i, o : bit;
begin
  dut : entity work.two port map (i, o);

  process
  begin
    wait for 1 ns;
    assert o = '1' severity failure;
    i <= '1';
    wait for 1 ns;
    assert o = '1' severity failure;
    wait;
  end process;
end behav;
