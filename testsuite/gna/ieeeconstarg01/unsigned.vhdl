library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std_unsigned.all;

entity static_unsigned is
end;

architecture behav of static_unsigned is
  constant a : std_ulogic_vector (3 downto 0) := "0101";
  constant b : std_ulogic_vector (3 downto 0) := "0010";
begin
  process
    variable u : std_ulogic_vector (3 downto 0) := "0111";
  begin
    case u is
      when a + b => report "sum";
      when others => report "wrong" severity failure;
    end case;
    wait;
  end process;
end;
