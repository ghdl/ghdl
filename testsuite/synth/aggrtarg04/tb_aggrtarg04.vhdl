entity tb_aggrtarg04 is
end tb_aggrtarg04;

architecture behav of tb_aggrtarg04 is
  signal a : natural range 0 to 7 := 0;
  signal b : natural range 0 to 300 := 0;
  signal o, p, q, r : natural range 0 to 511;
begin
  dut : entity work.aggrtarg04
    port map (a, b, o, p, q, r);

  process
  begin
    for i in 0 to 7 loop
      for j in 0 to 15 loop
        a <= i;
        b <= j * 20;
        wait for 1 ns;
        assert o = i + j * 20 severity failure;
        assert p = j * 20 - i + 7 severity failure;
        assert q = i * 8 + 7 - i severity failure;
        assert r = (7 - i) * 8 + i severity failure;
      end loop;
    end loop;
    wait;
  end process;
end behav;
