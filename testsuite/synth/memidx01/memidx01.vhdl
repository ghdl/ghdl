--  The depth of the memories is not a power of 2, and the index can be out of
--  range when the data is not used.
library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity memidx01 is
  port (clk : in std_logic;
        a : in unsigned (2 downto 0);
        o1, o2 : out std_logic_vector (7 downto 0));
end memidx01;

architecture rtl of memidx01 is
  type rom_t is array (0 to 4) of std_logic_vector (7 downto 0);
  constant rom : rom_t := (x"13", x"57", x"9b", x"df", x"24");
  signal mem : rom_t := (x"01", x"02", x"04", x"08", x"10");
begin
  process (a)
  begin
    if a < 5 then
      o1 <= rom (to_integer (a));
    else
      o1 <= x"00";
    end if;
  end process;

  process (a, mem)
  begin
    o2 <= x"ff";
    if a < 5 then
      o2 <= mem (to_integer (a));
    end if;
  end process;

  process (clk)
  begin
    if rising_edge (clk) then
      if a < 5 then
        mem (to_integer (a)) <= x"80";
      end if;
    end if;
  end process;
end rtl;
