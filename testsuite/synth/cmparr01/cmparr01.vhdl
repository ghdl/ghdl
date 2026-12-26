library ieee;
use ieee.std_logic_1164.all;

--  Predefined comparisons of arrays, in particular with different lengths.
entity cmparr01 is
  port (a, a2 : in std_logic_vector (2 downto 0);
        b : in std_logic_vector (0 to 4);
        o : out std_logic_vector (0 to 63));
end cmparr01;

architecture behav of cmparr01 is
  type color is (red, green, blue, white);
  type color_array is array (natural range <>) of color;
  constant c : std_logic_vector (3 downto 0) := "0110";
  signal n, n2 : std_logic_vector (0 downto 1);
  signal bv3 : bit_vector (1 to 3);
  signal bv2 : bit_vector (1 downto 0);
  signal s2 : string (1 to 2);
  signal s3 : string (1 to 3);
  signal e2 : color_array (1 to 2);
  signal e3 : color_array (1 to 3);
begin
  bv3 <= to_bitvector (a);
  bv2 <= to_bitvector (b (0 to 1));

  process (all)
  begin
    s3 <= "bcb";
    s2 <= "bb";
    if a (2) = '1' then
      s3 (1) <= 'a';
    end if;
    if a (1) = '1' then
      s2 (2) <= 'c';
    end if;
    e3 <= (green, white, red);
    e2 <= (green, blue);
    if a (0) = '1' then
      e2 (2) <= white;
    end if;
    if a (1) = '1' then
      e2 (1) <= blue;
    end if;
  end process;

  o (0) <= '1' when a < b else '0';
  o (1) <= '1' when a <= b else '0';
  o (2) <= '1' when a > b else '0';
  o (3) <= '1' when a >= b else '0';
  o (4) <= '1' when b < a else '0';
  o (5) <= '1' when b <= a else '0';
  o (6) <= '1' when b > a else '0';
  o (7) <= '1' when b >= a else '0';
  o (8) <= '1' when a < a2 else '0';
  o (9) <= '1' when a <= a2 else '0';
  o (10) <= '1' when a > a2 else '0';
  o (11) <= '1' when a >= a2 else '0';
  o (12) <= '1' when a < c else '0';
  o (13) <= '1' when a <= c else '0';
  o (14) <= '1' when a > c else '0';
  o (15) <= '1' when a >= c else '0';
  o (16) <= '1' when c < a else '0';
  o (17) <= '1' when c <= a else '0';
  o (18) <= '1' when c > a else '0';
  o (19) <= '1' when c >= a else '0';
  o (20) <= '1' when b < c else '0';
  o (21) <= '1' when b <= c else '0';
  o (22) <= '1' when b > c else '0';
  o (23) <= '1' when b >= c else '0';
  o (24) <= '1' when c < b else '0';
  o (25) <= '1' when c <= b else '0';
  o (26) <= '1' when c > b else '0';
  o (27) <= '1' when c >= b else '0';
  o (28) <= '1' when a < n else '0';
  o (29) <= '1' when a <= n else '0';
  o (30) <= '1' when a > n else '0';
  o (31) <= '1' when a >= n else '0';
  o (32) <= '1' when n < a else '0';
  o (33) <= '1' when n <= a else '0';
  o (34) <= '1' when n > a else '0';
  o (35) <= '1' when n >= a else '0';
  o (36) <= '1' when n < n2 else '0';
  o (37) <= '1' when n <= n2 else '0';
  o (38) <= '1' when n > n2 else '0';
  o (39) <= '1' when n >= n2 else '0';
  o (40) <= '1' when bv3 < bv2 else '0';
  o (41) <= '1' when bv3 <= bv2 else '0';
  o (42) <= '1' when bv3 > bv2 else '0';
  o (43) <= '1' when bv3 >= bv2 else '0';
  o (44) <= '1' when bv2 < bv3 else '0';
  o (45) <= '1' when bv2 <= bv3 else '0';
  o (46) <= '1' when bv2 > bv3 else '0';
  o (47) <= '1' when bv2 >= bv3 else '0';
  o (48) <= '1' when s2 < s3 else '0';
  o (49) <= '1' when s2 <= s3 else '0';
  o (50) <= '1' when s2 > s3 else '0';
  o (51) <= '1' when s2 >= s3 else '0';
  o (52) <= '1' when s3 < s2 else '0';
  o (53) <= '1' when s3 <= s2 else '0';
  o (54) <= '1' when s3 > s2 else '0';
  o (55) <= '1' when s3 >= s2 else '0';
  o (56) <= '1' when e2 < e3 else '0';
  o (57) <= '1' when e2 <= e3 else '0';
  o (58) <= '1' when e2 > e3 else '0';
  o (59) <= '1' when e2 >= e3 else '0';
  o (60) <= '1' when e3 < e2 else '0';
  o (61) <= '1' when e3 <= e2 else '0';
  o (62) <= '1' when e3 > e2 else '0';
  o (63) <= '1' when e3 >= e2 else '0';
end behav;
