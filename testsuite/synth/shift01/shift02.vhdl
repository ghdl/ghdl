--  Shift counts of 1 bit, and vectors of 1 element.
library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity shift02 is
  port (v : in unsigned (1 downto 0);
        n : in integer range 0 to 1;
        k : in unsigned (0 downto 0);
        v1 : in unsigned (0 downto 0);
        s1 : in signed (0 downto 0);
        o, p, q : out unsigned (1 downto 0);
        o1, p1 : out unsigned (0 downto 0);
        q1 : out signed (0 downto 0));
end shift02;

architecture behav of shift02 is
begin
  o <= v sll n;
  p <= shift_right (v, to_integer (k));
  q <= unsigned (shift_right (signed (v), n));
  o1 <= shift_left (v1, n);
  p1 <= shift_right (v1, n);
  q1 <= shift_right (s1, n);
end behav;
