library ieee;
use ieee.std_logic_1164.all;

entity err_next_event1 is
  port (clk, a, b, c : std_logic);
end;

architecture behav of err_next_event1 is
begin
  default clock is rising_edge (clk);

  a1 : assert always (a -> next_event (b)[0] (c));
end behav;
