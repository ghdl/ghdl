library ieee;
use ieee.std_logic_1164.all;

entity romval01 is
  port (i : in natural range 0 to 3;
        o1, o2, o3 : out std_logic_vector (3 downto 0));
end;

--  Tables which are signals assigned by a constant.
architecture behav of romval01 is
  type up_t is array (0 to 3) of std_logic_vector (3 downto 0);
  type down_t is array (3 downto 0) of std_logic_vector (3 downto 0);
  signal r : up_t;
  signal s : up_t := (others => x"0");
  signal t, u : down_t := (others => x"f");
begin
  r <= (x"1", x"2", x"3", x"4");
  s <= (x"5", x"6", x"7", x"8");
  t <= u;
  u <= (x"9", x"a", x"b", x"c");

  o1 <= r (i);
  o2 <= s (i);
  o3 <= t (i);
end;
