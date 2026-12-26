--  Truncation of a variable whose value is known.
library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity resizecst01 is
  port (a : std_logic;
        o : out std_logic_vector (3 downto 0));
end resizecst01;

architecture behav of resizecst01 is
begin
  process (all)
    variable v : unsigned (11 downto 0);
  begin
    v := to_unsigned (1617, 12);
    o <= (others => a);
    if signed (resize (v, 5)) < -14 then
      o (0) <= '0';
    end if;
    if resize (v, 5) = 17 then
      o (1) <= '1';
    end if;
    if resize (v, 4) > 1 then
      o (2) <= '1';
    end if;
    if signed (resize (v, 1)) = -1 then
      o (3) <= '0';
    end if;
  end process;
end behav;
