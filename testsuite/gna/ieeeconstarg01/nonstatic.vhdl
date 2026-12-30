library ieee;
use ieee.std_logic_1164.all;
use ieee.std_logic_arith.all;

entity nonstatic is
end;

architecture behav of nonstatic is
  constant a : unsigned (3 downto 0) := "0101";
begin
  process
    variable u : std_logic_vector (3 downto 0) := "0111";
  begin
    --  std_logic_arith is not a package of the LRM.
    case u is
      when conv_std_logic_vector (a, 4) => null;
      when others => null;
    end case;
    wait;
  end process;
end;
