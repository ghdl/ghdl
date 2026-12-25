library ieee;
use ieee.std_logic_1164.all;
use ieee.std_logic_arith.all;

entity conf01 is
  port (a : in unsigned (3 downto 0);
        k : in natural range 0 to 7;
        s : out signed (3 downto 0);
        o : out std_logic_vector (4 downto 0);
        q : out natural range 0 to 15);
end conf01;

architecture behav of conf01 is
begin
  s <= signed (a) - k;
  o <= unsigned ('0' & a) + k;
  q <= conv_integer (a);
end behav;
