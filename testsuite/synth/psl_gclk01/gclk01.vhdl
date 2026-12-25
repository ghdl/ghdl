--  Gated PSL clock.
library ieee;
use ieee.std_logic_1164.all;

entity gclk01 is
  port (clk, en, e2 : in std_logic;
        a, b : in std_logic);
end;

architecture behav of gclk01 is
begin
  default clock is rising_edge (clk) and en = '1';
  a1 : assert always a -> next b;
  a2 : assert (always {a; b} |-> not a)
    @ (en = '1' and rising_edge (clk));
  a3 : assert (always a -> next b) @ ((rising_edge (clk) and en = '1')
                                    and e2 = '1');
end;
