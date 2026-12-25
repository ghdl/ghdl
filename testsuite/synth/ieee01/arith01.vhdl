library ieee;
use ieee.std_logic_1164.all;
use ieee.std_logic_arith.all;

entity arith01 is
  port (ua : in unsigned (2 downto 0);
        ub : in unsigned (3 downto 0);
        sa : in signed (2 downto 0);
        sb : in signed (3 downto 0);
        m : in integer range -16 to 15;
        o : out std_logic_vector (0 to 38));
end arith01;

architecture behav of arith01 is
begin
  o (0) <= '1' when ua = m else '0';
  o (1) <= '1' when ua /= m else '0';
  o (2) <= '1' when ua < m else '0';
  o (3) <= '1' when ua <= m else '0';
  o (4) <= '1' when ua > m else '0';
  o (5) <= '1' when ua >= m else '0';
  o (6) <= '1' when m = ua else '0';
  o (7) <= '1' when m /= ua else '0';
  o (8) <= '1' when m < ua else '0';
  o (9) <= '1' when m <= ua else '0';
  o (10) <= '1' when m > ua else '0';
  o (11) <= '1' when m >= ua else '0';
  o (12) <= '1' when conv_integer (ua) = m else '0';
  o (13) <= '1' when conv_signed (ua, 4) = sb else '0';
  o (14) <= '1' when conv_unsigned (ua, 4) = ub else '0';
  o (15) <= '1' when shr (ua, ub) = ua else '0';
  o (16) <= '1' when shl (ua, ub) = ua else '0';
  o (17) <= '1' when sa = m else '0';
  o (18) <= '1' when sa /= m else '0';
  o (19) <= '1' when sa < m else '0';
  o (20) <= '1' when sa <= m else '0';
  o (21) <= '1' when sa > m else '0';
  o (22) <= '1' when sa >= m else '0';
  o (23) <= '1' when m = sa else '0';
  o (24) <= '1' when m /= sa else '0';
  o (25) <= '1' when m < sa else '0';
  o (26) <= '1' when m <= sa else '0';
  o (27) <= '1' when m > sa else '0';
  o (28) <= '1' when m >= sa else '0';
  o (29) <= '1' when conv_integer (sa) = m else '0';
  o (30) <= '1' when conv_signed (sa, 4) = sb else '0';
  o (31) <= '1' when conv_unsigned (sa, 4) = ub else '0';
  o (32) <= '1' when shr (sa, ub) = sa else '0';
  o (33) <= '1' when shl (sa, ub) = sa else '0';
  o (34) <= '1' when shr (unsigned'("01111"), unsigned'("00000")) = 15 else '0';
  o (35) <= '1' when conv_std_logic_vector (m, 3) = conv_std_logic_vector (ua, 3) else '0';
  o (36) <= '1' when signed'("011") = 11 else '0';
  o (37) <= '1' when sa + sb = sb else '0';
  o (38) <= '1' when unsigned (sa) * ub = 6 else '0';
end behav;
