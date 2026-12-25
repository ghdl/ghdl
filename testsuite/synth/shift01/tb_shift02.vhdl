library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity tb_shift02 is
end tb_shift02;

architecture behav of tb_shift02 is
  signal v, o, p, q : unsigned (1 downto 0);
  signal n : integer range 0 to 1;
  signal k, v1, o1, p1 : unsigned (0 downto 0);
  signal s1, q1 : signed (0 downto 0);
begin
  dut : entity work.shift02
    port map (v => v, n => n, k => k, v1 => v1, s1 => s1,
              o => o, p => p, q => q, o1 => o1, p1 => p1, q1 => q1);

  process
  begin
    for i in 0 to 15 loop
      v <= to_unsigned (i mod 4, 2);
      n <= (i / 4) mod 2;
      k <= to_unsigned ((i / 4) mod 2, 1);
      v1 <= to_unsigned (i / 8, 1);
      s1 <= signed (to_unsigned (i / 8, 1));
      wait for 1 ns;
      assert o = shift_left (v, n) report "o" severity failure;
      assert p = shift_right (v, n) report "p" severity failure;
      assert q = unsigned (shift_right (signed (v), n))
        report "q" severity failure;
      assert o1 = shift_left (v1, n) report "o1" severity failure;
      assert p1 = shift_right (v1, n) report "p1" severity failure;
      assert q1 = shift_right (s1, n) report "q1" severity failure;
    end loop;
    wait;
  end process;
end behav;
