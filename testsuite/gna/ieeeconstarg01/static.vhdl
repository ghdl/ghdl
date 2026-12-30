library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_bit.all;

entity static_bit is
end;

architecture behav of static_bit is
  constant a : unsigned (3 downto 0) := "0101";
  constant s : signed (3 downto 0) := "1011";
  constant v : bit_vector (3 downto 0) := "0001";
  constant l : std_ulogic := 'H';
begin
  process
    variable u : unsigned (3 downto 0) := "0111";
    variable w : std_ulogic_vector (3 downto 0) := "0001";
  begin
    --  Operations of numeric_bit and std_logic_1164 are locally static.
    case u is
      when a + 2 => report "sum";
      when others => report "wrong" severity failure;
    end case;
    case w is
      when to_x01 (v) => report "x01";
      when others => report "wrong" severity failure;
    end case;
    case w (0) is
      when to_ux01 (l) => report "ux01";
      when others => report "wrong" severity failure;
    end case;
    wait;
  end process;
end;
