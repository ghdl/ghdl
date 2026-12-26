library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity cmp01 is
  port (o : out std_logic_vector (0 to 6);
        m : out std_logic_vector (3 downto 0));
end cmp01;

architecture behav of cmp01 is
begin
  o (0) <= '1' when signed'("011") = 11 else '0';
  o (1) <= '1' when signed'("011") < 11 else '0';
  o (2) <= '1' when signed'("111") > -9 else '0';
  o (3) <= '1' when signed'("111") = -9 else '0';
  o (4) <= '1' when signed'("110") = -2 else '0';
  --  The integer is truncated by the matching operators.
  o (5) <= signed'("011") ?= 11;
  o (6) <= unsigned'("011") ?>= 10;
  m <= std_logic_vector (minimum (signed'("0011"), signed'("1")));
end behav;
