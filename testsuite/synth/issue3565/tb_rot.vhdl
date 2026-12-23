entity tb_rot is
end tb_rot;

library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

architecture behav of tb_rot is
  signal n : unsigned(3 downto 0) := "0000";
  signal i5 : natural range 0 to 5;
  signal a8, l8, r8, l8_9, r8_9 : unsigned(7 downto 0) := (others => '0');
  signal a6, l6, r6, l6_i5, r6_i5, l6_7, r6_7 : unsigned(5 downto 0)
    := (others => '0');
  signal a5, l5, r5 : unsigned(4 downto 0) := (others => '0');
  signal a1, l1, r1 : unsigned(0 downto 0) := (others => '0');

  --  Reference: rotate one bit at a time.
  function rol_ref (v : unsigned; cnt : natural) return unsigned
  is
    variable res : unsigned(v'length - 1 downto 0) := v;
  begin
    for i in 1 to cnt loop
      res := res (res'left - 1 downto 0) & res (res'left);
    end loop;
    return res;
  end rol_ref;

  function ror_ref (v : unsigned; cnt : natural) return unsigned
  is
    variable res : unsigned(v'length - 1 downto 0) := v;
  begin
    for i in 1 to cnt loop
      res := res (0) & res (res'left downto 1);
    end loop;
    return res;
  end ror_ref;
begin
  dut: entity work.rot
    port map (n => n, i5 => i5,
              a8 => a8, l8 => l8, r8 => r8, l8_9 => l8_9, r8_9 => r8_9,
              a6 => a6, l6 => l6, r6 => r6, l6_i5 => l6_i5, r6_i5 => r6_i5,
              l6_7 => l6_7, r6_7 => r6_7,
              a5 => a5, l5 => l5, r5 => r5,
              a1 => a1, l1 => l1, r1 => r1);

  process
  begin
    for c in 0 to 15 loop
      n <= to_unsigned (c, 4);
      i5 <= c mod 6;
      for v in 0 to 255 loop
        a8 <= to_unsigned (v, 8);
        a6 <= to_unsigned (v mod 64, 6);
        a5 <= to_unsigned (v mod 32, 5);
        a1 <= to_unsigned (v mod 2, 1);
        wait for 1 ns;
        assert l8 = rol_ref (a8, c) report "l8" severity failure;
        assert r8 = ror_ref (a8, c) report "r8" severity failure;
        assert l8_9 = rol_ref (a8, 9) report "l8_9" severity failure;
        assert r8_9 = ror_ref (a8, 9) report "r8_9" severity failure;
        assert l6 = rol_ref (a6, c) report "l6" severity failure;
        assert r6 = ror_ref (a6, c) report "r6" severity failure;
        assert l6_i5 = rol_ref (a6, i5) report "l6_i5" severity failure;
        assert r6_i5 = ror_ref (a6, i5) report "r6_i5" severity failure;
        assert l6_7 = rol_ref (a6, 7) report "l6_7" severity failure;
        assert r6_7 = ror_ref (a6, 7) report "r6_7" severity failure;
        assert l5 = rol_ref (a5, c) report "l5" severity failure;
        assert r5 = ror_ref (a5, c) report "r5" severity failure;
        assert l1 = a1 report "l1" severity failure;
        assert r1 = a1 report "r1" severity failure;
      end loop;
    end loop;
    wait;
  end process;
end behav;
