entity tb_nstd01 is
end tb_nstd01;

library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

architecture behav of tb_nstd01 is
  signal ua : unsigned (2 downto 0);
  signal ub : unsigned (3 downto 0);
  signal sa : signed (2 downto 0);
  signal sb : signed (3 downto 0);
  signal uc : unsigned (7 downto 0);
  signal sc : signed (7 downto 0);
  signal s1 : signed (0 downto 0);
  signal l : std_logic;
  signal k : natural range 0 to 15;
  signal m : integer range -8 to 7;
  signal o, r : std_logic_vector (0 to 69);
begin
  dut: entity work.nstd01
    port map (ua, ub, sa, sb, uc, sc, s1, l, k, m, o);

  --  Reference.
  r (0) <= ua ?= k;
  r (1) <= ua ?/= k;
  r (2) <= ua ?< k;
  r (3) <= ua ?<= k;
  r (4) <= ua ?> k;
  r (5) <= ua ?>= k;
  r (6) <= k ?= ua;
  r (7) <= k ?/= ua;
  r (8) <= k ?< ua;
  r (9) <= k ?<= ua;
  r (10) <= k ?> ua;
  r (11) <= k ?>= ua;
  r (12) <= '1' when ua = k else '0';
  r (13) <= '1' when ua /= k else '0';
  r (14) <= '1' when ua < k else '0';
  r (15) <= '1' when ua <= k else '0';
  r (16) <= '1' when ua > k else '0';
  r (17) <= '1' when ua >= k else '0';
  r (18) <= '1' when rotate_left (ua, k) = ub else '0';
  r (19) <= '1' when rotate_right (ua, k) = ub else '0';
  r (20) <= '1' when std_match (ua, "1-0") else '0';
  r (21) <= '1' when std_match (ua, "0--") else '0';
  r (22) <= '1' when l + ua = ub else '0';
  r (23) <= '1' when l - ua = ub else '0';
  r (24) <= '1' when to_X01 (ua) = ua else '0';
  r (25) <= '1' when to_X01Z (ua) = ua else '0';
  r (26) <= '1' when to_UX01 (ua) = ua else '0';
  r (27) <= '1' when find_leftmost (uc, l) = -1 else '0';
  r (28) <= '1' when find_rightmost (uc, l) = -1 else '0';
  r (29) <= '1' when find_leftmost (uc, l) = 3 else '0';
  r (30) <= sa ?= m;
  r (31) <= sa ?/= m;
  r (32) <= sa ?< m;
  r (33) <= sa ?<= m;
  r (34) <= sa ?> m;
  r (35) <= sa ?>= m;
  r (36) <= m ?= sa;
  r (37) <= m ?/= sa;
  r (38) <= m ?< sa;
  r (39) <= m ?<= sa;
  r (40) <= m ?> sa;
  r (41) <= m ?>= sa;
  r (42) <= '1' when sa = m else '0';
  r (43) <= '1' when sa /= m else '0';
  r (44) <= '1' when sa < m else '0';
  r (45) <= '1' when sa <= m else '0';
  r (46) <= '1' when sa > m else '0';
  r (47) <= '1' when sa >= m else '0';
  r (48) <= '1' when rotate_left (sa, k) = sb else '0';
  r (49) <= '1' when rotate_right (sa, k) = sb else '0';
  r (50) <= '1' when std_match (sa, "1-0") else '0';
  r (51) <= '1' when std_match (sa, "0--") else '0';
  r (52) <= '1' when to_X01 (sa) = sa else '0';
  r (53) <= '1' when to_X01Z (sa) = sa else '0';
  r (54) <= '1' when to_UX01 (sa) = sa else '0';
  r (55) <= '1' when find_leftmost (sc, l) = -1 else '0';
  r (56) <= '1' when find_rightmost (sc, l) = -1 else '0';
  r (57) <= '1' when find_leftmost (sc, l) = 3 else '0';
  r (58) <= '1' when l + sa = sb else '0';
  r (59) <= '1' when l - sa = sb else '0';
  r (60) <= ua ?< 0;
  r (61) <= '1' when to_signed (m, sa) = sa else '0';
  r (62) <= '1' when - s1 = s1 else '0';
  r (63) <= '1' when abs (s1) = s1 else '0';
  r (64) <= '1' when s1 = - s1 else '0';
  r (65) <= '1' when signed'("1") <= -7 else '0';
  r (66) <= '1' when signed'("011") = 11 else '0';
  r (67) <= '1' when signed'("110") = 6 else '0';
  r (68) <= '1' when signed'("110") > -10 else '0';
  r (69) <= '1' when minimum (signed'("011"), signed'("1")) = -1 else '0';

  process
  begin
    for i in 0 to 4095 loop
      ua <= to_unsigned (i / 16 mod 8, 3);
      ub <= to_unsigned (i mod 16, 4);
      sa <= signed (to_unsigned (i / 16 mod 8, 3));
      sb <= signed (to_unsigned (i mod 16, 4));
      uc <= to_unsigned (i mod 256, 8);
      sc <= signed (to_unsigned (i mod 256, 8));
      s1 <= signed (to_unsigned (i mod 2, 1));
      l <= to_unsigned (i / 2048, 1)(0);
      k <= i / 128 mod 16;
      m <= i / 128 mod 16 - 8;
      wait for 1 ns;
      assert o = r report "error for " & integer'image (i) severity failure;
    end loop;
    wait;
  end process;
end behav;
