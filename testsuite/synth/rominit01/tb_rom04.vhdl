entity tb_rom04 is
end tb_rom04;

architecture behav of tb_rom04 is
  signal c : bit;
  signal i, j : natural range 0 to 7;
  signal o : bit_vector (7 downto 0);
begin
  dut : entity work.rom04
    port map (c => c, i => i, j => j, o => o);

  process
    variable v : bit_vector (7 downto 0);
  begin
    wait for 1 ns;
    assert o = x"00" severity failure;
    c <= '1';
    for ki in 0 to 7 loop
      for kj in 0 to 7 loop
        i <= ki;
        j <= kj;
        wait for 1 ns;
        v := x"59";
        v (ki) := v (kj);
        assert o = v severity failure;
      end loop;
    end loop;
    wait;
  end process;
end behav;
