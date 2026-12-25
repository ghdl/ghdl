library ieee;
use ieee.std_logic_1164.all;
use ieee.std_logic_arith.all;

entity shift01 is
  port (a : in std_logic;
        o, p : out std_logic_vector (4 downto 0));
end shift01;

architecture behav of shift01 is
  function pass (s : std_logic; v : std_logic_vector) return std_logic_vector
  is
    variable r : std_logic_vector (v'length - 1 downto 0) := v;
  begin
    if s = '0' then
      r := not r;
    end if;
    return r;
  end pass;
begin
  --  Shift by 0.
  o <= std_logic_vector (shr (unsigned'("01101"), unsigned'("000")));
  p <= pass (a, std_logic_vector (shl (signed'("10011"), unsigned'("000"))));
end behav;
