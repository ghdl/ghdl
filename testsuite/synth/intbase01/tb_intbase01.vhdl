entity tb_intbase01 is
end tb_intbase01;

architecture behav of tb_intbase01 is
  signal n : natural range 0 to 7;
  signal o1, o2, o3 : integer range -200 to 200;
begin
  dut : entity work.intbase01
    port map (n, o1, o2, o3);

  process
    variable x, y, z, r : integer;
  begin
    for i in 0 to 7 loop
      n <= i;
      wait for 1 ns;
      x := i / 2;
      y := i - 4;
      z := i + 10;
      assert o1 = 3 - x + x * 3 - 2
        report "o1: " & integer'image (o1) severity failure;
      assert o2 = abs y - y * y * y
        report "o2: " & integer'image (o2) severity failure;
      r := (z - 12) * (20 - z) - (i mod 13) + 1;
      assert o3 = r
        report "o3: " & integer'image (o3) severity failure;
    end loop;
    wait;
  end process;
end behav;
