--  Comparisons with a null vector: always false, except for "/=".
library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity nullcmp01 is
  generic (w : natural := 0);
  port (a : in std_logic_vector (3 downto 0);
        i : in integer range -8 to 7;
        o : out std_logic_vector (0 to 14));
end nullcmp01;

architecture rtl of nullcmp01 is
  constant n : unsigned (w - 1 downto 0) := (others => '0');
  constant z : signed (w - 1 downto 0) := (others => '0');

  function to_sl (b : boolean) return std_logic is
  begin
    if b then
      return '1';
    else
      return '0';
    end if;
  end to_sl;
begin
  process (a, i)
    variable u : unsigned (3 downto 0);
    variable s : signed (3 downto 0);
  begin
    u := unsigned (a);
    s := signed (a);
    o <= to_sl (u = n) & to_sl (u /= n) & to_sl (u < n)
         & to_sl (u <= n) & to_sl (n > u) & to_sl (n >= u)
         & to_sl (s = z) & to_sl (z /= s) & to_sl (s < z)
         & to_sl (z <= s) & to_sl (s > z) & to_sl (s >= z)
         & to_sl (z = i) & to_sl (i /= z) & to_sl (z <= i);
  end process;
end rtl;
