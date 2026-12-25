entity tb_succ01 is
end tb_succ01;

architecture behav of tb_succ01 is
  signal n : integer range 0 to 9 := 1;
  signal m : integer range -5 to 3 := 0;
  signal a : integer range 4 to 6 := 4;
  signal s, p, l, r, ms, mp, ks, kp : integer;
begin
  dut: entity work.succ01
    port map (n, m, a, s, p, l, r, ms, mp, ks, kp);

  process
  begin
    for i in 1 to 8 loop
      n <= i;
      m <= i - 6;
      a <= 4 + i mod 3;
      wait for 1 ns;
      assert s = i + 1 severity failure;
      assert p = i - 1 severity failure;
      assert l = i - 5 severity failure;
      assert r = i - 7 severity failure;
      assert ms = i + 1 severity failure;
      assert mp = i - 7 severity failure;
      assert ks = 5 + i mod 3 severity failure;
      assert kp = 3 + i mod 3 severity failure;
    end loop;
    wait;
  end process;
end behav;
