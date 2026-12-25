entity tb_arith01 is
end tb_arith01;

library ieee;
use ieee.std_logic_1164.all;
use ieee.std_logic_arith.all;

architecture behav of tb_arith01 is
  signal ua : unsigned (2 downto 0);
  signal ub : unsigned (3 downto 0);
  signal sa : signed (2 downto 0);
  signal sb : signed (3 downto 0);
  signal m : integer range -16 to 15;
  signal o, r : std_logic_vector (0 to 38);
begin
  dut: entity work.arith01
    port map (ua, ub, sa, sb, m, o);

  --  Reference.
  r (0) <= '1' when ua = m else '0';
  r (1) <= '1' when ua /= m else '0';
  r (2) <= '1' when ua < m else '0';
  r (3) <= '1' when ua <= m else '0';
  r (4) <= '1' when ua > m else '0';
  r (5) <= '1' when ua >= m else '0';
  r (6) <= '1' when m = ua else '0';
  r (7) <= '1' when m /= ua else '0';
  r (8) <= '1' when m < ua else '0';
  r (9) <= '1' when m <= ua else '0';
  r (10) <= '1' when m > ua else '0';
  r (11) <= '1' when m >= ua else '0';
  r (12) <= '1' when conv_integer (ua) = m else '0';
  r (13) <= '1' when conv_signed (ua, 4) = sb else '0';
  r (14) <= '1' when conv_unsigned (ua, 4) = ub else '0';
  r (15) <= '1' when shr (ua, ub) = ua else '0';
  r (16) <= '1' when shl (ua, ub) = ua else '0';
  r (17) <= '1' when sa = m else '0';
  r (18) <= '1' when sa /= m else '0';
  r (19) <= '1' when sa < m else '0';
  r (20) <= '1' when sa <= m else '0';
  r (21) <= '1' when sa > m else '0';
  r (22) <= '1' when sa >= m else '0';
  r (23) <= '1' when m = sa else '0';
  r (24) <= '1' when m /= sa else '0';
  r (25) <= '1' when m < sa else '0';
  r (26) <= '1' when m <= sa else '0';
  r (27) <= '1' when m > sa else '0';
  r (28) <= '1' when m >= sa else '0';
  r (29) <= '1' when conv_integer (sa) = m else '0';
  r (30) <= '1' when conv_signed (sa, 4) = sb else '0';
  r (31) <= '1' when conv_unsigned (sa, 4) = ub else '0';
  r (32) <= '1' when shr (sa, ub) = sa else '0';
  r (33) <= '1' when shl (sa, ub) = sa else '0';
  r (34) <= '1' when shr (unsigned'("01111"), unsigned'("00000")) = 15 else '0';
  r (35) <= '1' when conv_std_logic_vector (m, 3) = conv_std_logic_vector (ua, 3) else '0';
  r (36) <= '1' when signed'("011") = 11 else '0';
  r (37) <= '1' when sa + sb = sb else '0';
  r (38) <= '1' when unsigned (sa) * ub = 6 else '0';

  process
  begin
    for i in 0 to 4095 loop
      ua <= conv_unsigned (i / 16, 3);
      ub <= conv_unsigned (i, 4);
      sa <= conv_signed (i / 16, 3);
      sb <= conv_signed (i, 4);
      m <= i / 128 mod 32 - 16;
      wait for 1 ns;
      assert o = r report "error for " & integer'image (i) severity failure;
    end loop;
    wait;
  end process;
end behav;
