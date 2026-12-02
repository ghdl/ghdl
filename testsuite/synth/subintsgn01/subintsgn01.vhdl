library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity subintsgn01 is
  port (a : signed (7 downto 0);
        i : integer range -100 to 100;
        o1 : out signed (7 downto 0);
        o2 : out signed (7 downto 0);
        o3 : out signed (7 downto 0));
end subintsgn01;

architecture behav of subintsgn01 is
begin
  o1 <= 0 - a;
  o2 <= 5 - a;
  o3 <= i - a;
end behav;
