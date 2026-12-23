library ieee;
use ieee.std_logic_1164.all;

entity err1 is
end err1;

architecture behav of err1 is
  signal clk, d : std_logic := '0';
begin
  clk <= not clk after 5 ns when now < 100 ns;

  default clock is rising_edge (clk);

  --  Not handled in simulation: must be reported.
  assert always ((rose (d) = true) -> d = '1');
end behav;
