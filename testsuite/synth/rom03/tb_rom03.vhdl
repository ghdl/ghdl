entity tb_rom03 is
end tb_rom03;

architecture behav of tb_rom03 is
  signal i : natural range 0 to 3;
  signal o : bit_vector (7 downto 0);
begin
  dut : entity work.rom03
    port map (i => i, o => o);

  process
  begin
    i <= 1;
    wait for 1 ns;
    assert o = x"78" severity failure;
    i <= 3;
    wait for 1 ns;
    assert o = x"a9" severity failure;
    wait;
  end process;
end behav;
