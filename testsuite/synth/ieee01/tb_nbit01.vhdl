entity tb_nbit01 is
end tb_nbit01;

library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_bit.all;

architecture behav of tb_nbit01 is
  signal ua : unsigned (2 downto 0);
  signal ub : unsigned (3 downto 0);
  signal sa : signed (2 downto 0);
  signal sb : signed (3 downto 0);
  signal k : natural range 0 to 15;
  signal m : integer range -8 to 7;
  signal o, r : std_logic_vector (0 to 82);
begin
  dut: entity work.nbit01
    port map (ua, ub, sa, sb, k, m, o);

  --  Reference.
  r (0) <= '1' when ua = ub else '0';
  r (1) <= '1' when ua = k else '0';
  r (2) <= '1' when k = ub else '0';
  r (3) <= '1' when ua /= ub else '0';
  r (4) <= '1' when ua /= k else '0';
  r (5) <= '1' when k /= ub else '0';
  r (6) <= '1' when ua < ub else '0';
  r (7) <= '1' when ua < k else '0';
  r (8) <= '1' when k < ub else '0';
  r (9) <= '1' when ua <= ub else '0';
  r (10) <= '1' when ua <= k else '0';
  r (11) <= '1' when k <= ub else '0';
  r (12) <= '1' when ua > ub else '0';
  r (13) <= '1' when ua > k else '0';
  r (14) <= '1' when k > ub else '0';
  r (15) <= '1' when ua >= ub else '0';
  r (16) <= '1' when ua >= k else '0';
  r (17) <= '1' when k >= ub else '0';
  r (18) <= '1' when ua + ub = ub else '0';
  r (19) <= '1' when ua - ub = ub else '0';
  r (20) <= '1' when  (resize (ua, 4) and ub) = ub else '0';
  r (21) <= '1' when  (resize (ua, 4) xnor ub) = ub else '0';
  r (22) <= '1' when maximum (ua, ub) = ub else '0';
  r (23) <= '1' when minimum (ua, ub) = ub else '0';
  r (24) <= '1' when shift_left (ua, k) = ub else '0';
  r (25) <= '1' when shift_right (ua, k) = ub else '0';
  r (26) <= '1' when rotate_left (ua, k) = ub else '0';
  r (27) <= '1' when rotate_right (ua, k) = ub else '0';
  r (28) <= '1' when resize (ua, 2) = ub else '0';
  r (29) <= '1' when to_integer (ua) = k else '0';
  r (30) <= '1' when not ua = ub else '0';
  r (31) <= '1' when (ua ?= k) = '1' else '0';
  r (32) <= '1' when (ua ?/= k) = '1' else '0';
  r (33) <= '1' when (ua ?< k) = '1' else '0';
  r (34) <= '1' when (ua ?<= k) = '1' else '0';
  r (35) <= '1' when (ua ?> k) = '1' else '0';
  r (36) <= '1' when (ua ?>= k) = '1' else '0';
  r (37) <= '1' when find_leftmost (ua, '1') = 2 else '0';
  r (38) <= '1' when find_rightmost (ua, '1') = 0 else '0';
  r (39) <= '1' when sa = sb else '0';
  r (40) <= '1' when sa = m else '0';
  r (41) <= '1' when m = sb else '0';
  r (42) <= '1' when sa /= sb else '0';
  r (43) <= '1' when sa /= m else '0';
  r (44) <= '1' when m /= sb else '0';
  r (45) <= '1' when sa < sb else '0';
  r (46) <= '1' when sa < m else '0';
  r (47) <= '1' when m < sb else '0';
  r (48) <= '1' when sa <= sb else '0';
  r (49) <= '1' when sa <= m else '0';
  r (50) <= '1' when m <= sb else '0';
  r (51) <= '1' when sa > sb else '0';
  r (52) <= '1' when sa > m else '0';
  r (53) <= '1' when m > sb else '0';
  r (54) <= '1' when sa >= sb else '0';
  r (55) <= '1' when sa >= m else '0';
  r (56) <= '1' when m >= sb else '0';
  r (57) <= '1' when sa + sb = sb else '0';
  r (58) <= '1' when sa - sb = sb else '0';
  r (59) <= '1' when  (resize (sa, 4) and sb) = sb else '0';
  r (60) <= '1' when  (resize (sa, 4) xnor sb) = sb else '0';
  r (61) <= '1' when maximum (sa, sb) = sb else '0';
  r (62) <= '1' when minimum (sa, sb) = sb else '0';
  r (63) <= '1' when shift_left (sa, k) = sb else '0';
  r (64) <= '1' when shift_right (sa, k) = sb else '0';
  r (65) <= '1' when rotate_left (sa, k) = sb else '0';
  r (66) <= '1' when rotate_right (sa, k) = sb else '0';
  r (67) <= '1' when resize (sa, 2) = sb else '0';
  r (68) <= '1' when to_integer (sa) = m else '0';
  r (69) <= '1' when not sa = sb else '0';
  r (70) <= '1' when (sa ?= m) = '1' else '0';
  r (71) <= '1' when (sa ?/= m) = '1' else '0';
  r (72) <= '1' when (sa ?< m) = '1' else '0';
  r (73) <= '1' when (sa ?<= m) = '1' else '0';
  r (74) <= '1' when (sa ?> m) = '1' else '0';
  r (75) <= '1' when (sa ?>= m) = '1' else '0';
  r (76) <= '1' when find_leftmost (sa, '1') = 2 else '0';
  r (77) <= '1' when find_rightmost (sa, '1') = 0 else '0';
  r (78) <= '1' when - sa = sb else '0';
  r (79) <= '1' when abs (sa) = sb else '0';
  r (80) <= '1' when signed'("1") <= -7 else '0';
  r (81) <= '1' when signed'("011") = 11 else '0';
  r (82) <= '1' when minimum (signed'("011"), signed'("1")) = -1 else '0';

  process
  begin
    for i in 0 to 2047 loop
      ua <= to_unsigned (i / 16 mod 8, 3);
      ub <= to_unsigned (i mod 16, 4);
      sa <= signed (to_unsigned (i / 16 mod 8, 3));
      sb <= signed (to_unsigned (i mod 16, 4));
      k <= i / 128 mod 16;
      m <= i / 128 mod 16 - 8;
      wait for 1 ns;
      assert o = r report "error for " & integer'image (i) severity failure;
    end loop;
    wait;
  end process;
end behav;
