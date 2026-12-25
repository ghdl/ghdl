use work.pkg.all;

entity tb_dispint01 is
end entity;

architecture behav of tb_dispint01 is
  signal x : x_coord := 0;
  signal speed : speed_t := 0;
  signal flip_x : x_coord;
  signal half : small_x;
  signal low : x_coord range 0 to 7;
  signal back : speed_t;
begin
  dut : entity work.dispint01 port map (x, speed, flip_x, half, low, back);

  process
  begin
    for i in 0 to 639 loop
      x <= x_coord (i);
      speed <= speed_t (2 * i - 639);
      wait for 1 ns;
      assert integer (flip_x) = 639 - i severity failure;
      assert integer (half) = i mod 101 severity failure;
      assert integer (low) = i mod 8 severity failure;
      assert integer (back) = 639 - 2 * i severity failure;
    end loop;
    wait;
  end process;
end architecture;
