--  A natural above 2**31 - 1 (with 64 bit integers).
library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity large is
  port (a : unsigned (31 downto 0);
        sum : out unsigned (31 downto 0));
end large;

architecture behav of large is
  constant offset : natural := 3000000000;
begin
  sum <= a + offset;
end behav;
