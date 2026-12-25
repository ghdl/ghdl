--  Multiplication of a vector by an integer.
library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity smul01 is
  port (u : in unsigned (3 downto 0);
        s : in signed (3 downto 0);
        n : in natural range 0 to 15;
        i : in integer range -8 to 7;
        un, nu : out unsigned (7 downto 0);
        si, si1 : out signed (7 downto 0);
        --  The integer doesn't fit in the vector: it is truncated.
        nt : in natural range 0 to 31;
        it : in integer range -16 to 15;
        unt, nut : out unsigned (7 downto 0);
        sit, ist : out signed (7 downto 0));
end smul01;

architecture behav of smul01 is
begin
  un <= u * n;
  nu <= n * u;
  si <= s * i;
  si1 <= i * s;

  unt <= u * nt;
  nut <= nt * u;
  sit <= s * it;
  ist <= it * s;
end behav;
