library ieee;
use ieee.std_logic_1164.all;

entity err02 is
  port (clk, a, b : std_logic);
end err02;

architecture behav of err02 is
begin
  a1 : assert always (a -> next b) @(clk);
end behav;
