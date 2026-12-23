library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity neg is
  generic (w : positive := 40);
  port (a : in  signed(w - 1 downto 0);
        add1 : out signed(w - 1 downto 0);
        add2 : out signed(w - 1 downto 0);
        sub1 : out signed(w - 1 downto 0);
        min : out signed(w - 1 downto 0);
        eq : out std_logic;
        lt : out std_logic);
end neg;

architecture behav of neg is
begin
  add1 <= a + (-5);
  add2 <= (-5) + a;
  sub1 <= a - (-5);
  min <= a + integer'low;
  eq <= '1' when a = -5 else '0';
  lt <= '1' when a < -5 else '0';
end behav;
