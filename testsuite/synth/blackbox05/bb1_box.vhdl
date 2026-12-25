library ieee;
use ieee.std_logic_1164.all;

entity bb1_box is
  generic (n : integer; p : natural; s : string; b : boolean;
           r : real; t : time);
  port (i : in std_logic; o : out std_logic);
end;

architecture behav of bb1_box is
begin
  assert (n = -5 and p = 7 and s = "ab" and b and r = 2.5 and t = 3 ns)
    or (n = 6 and p = 8 and s = "abc" and not b and r = -1.0 and t = 1 us)
    severity failure;
  o <= '1' when n < 0 else i;
end;
