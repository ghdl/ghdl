library ieee;
use ieee.std_logic_1164.all;

entity rompart01 is
  port (i : in natural range 0 to 2;
        o, p : out std_logic_vector (2 downto 0));
end;

--  Dynamic reads which cover only a part of a constant signal: the rest of
--  its value must be kept.
architecture behav of rompart01 is
  subtype word is std_logic_vector (2 downto 0);
  type matrix is array (0 to 1, 0 to 2) of word;
  signal s : matrix := (("000", "001", "010"), ("011", "100", "101"));
  signal t : matrix := (("111", "110", "101"), ("100", "011", "010"));
begin
  o <= s (1, i);
  p <= t (1, 2 - i);
end;
