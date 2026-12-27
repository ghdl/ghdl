library ieee;
use ieee.std_logic_1164.all;

entity romval02 is
  port (i : in natural range 0 to 2;
        o, p : out std_logic_vector (2 downto 0));
end;

--  Signals assigned by a constant, of which only a part is read.
architecture behav of romval02 is
  type matrix is array (0 to 1, 0 to 2) of std_logic_vector (2 downto 0);
  signal s, t : matrix;
begin
  s <= (("000", "001", "010"), ("011", "100", "101"));
  t <= (("111", "110", "101"), ("100", "011", "010"));

  o <= s (1, i);
  p <= t (1, 2 - i);
end;
