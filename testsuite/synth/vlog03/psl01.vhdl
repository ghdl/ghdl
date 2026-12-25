library ieee;
use ieee.std_logic_1164.all;

entity psl01 is
  port (clk, a, b : in std_logic);
end psl01;

architecture behav of psl01 is
begin
  default clock is rising_edge (clk);

  assume always (a = '1' -> next b = '1');
  cover {a = '1'; b = '1'};
end behav;
