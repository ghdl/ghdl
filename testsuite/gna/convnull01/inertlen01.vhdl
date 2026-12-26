--  The length of the actual doesn't match.
library ieee;
use ieee.numeric_bit.all;

entity inertlen01_sub is
  port (i : in unsigned (3 downto 0));
end inertlen01_sub;

architecture behav of inertlen01_sub is
begin
end behav;

library ieee;
use ieee.numeric_bit.all;

entity inertlen01 is
end inertlen01;

architecture behav of inertlen01 is
  signal s : unsigned (2 downto 0);
begin
  inst : entity work.inertlen01_sub
    port map (i => s + 1);
end behav;
