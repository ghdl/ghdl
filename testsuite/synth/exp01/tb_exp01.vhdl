entity tb_exp01 is
end entity;

architecture behav of tb_exp01 is
  signal a : integer range 0 to 639 := 0;
  signal s : integer range -7 to 7 := 0;
  signal p0, p1, p2, p3, p5 : integer;
  signal near : boolean;
begin
  dut : entity work.exp01 port map (a, s, p0, p1, p2, p3, p5, near);

  process
  begin
    for i in 0 to 639 loop
      a <= i;
      s <= i mod 15 - 7;
      wait for 1 ns;
      assert p0 = 1 severity failure;
      assert p1 = s severity failure;
      assert p2 = a * a severity failure;
      assert p3 = s * s * s severity failure;
      assert p5 = s * s * s * s * s severity failure;
      assert near = ((a - 80) * (a - 80) + (s - 3) * (s - 3) <= 1600)
        severity failure;
    end loop;
    wait;
  end process;
end architecture;
