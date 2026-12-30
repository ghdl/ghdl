--  A two dimensional table with an initial value, whose rows are accessed
--  with constant indexes.
library ieee;
use ieee.std_logic_1164.all;

entity rows is
  port (clk, we : std_logic;
        addr : natural range 0 to 7;
        din : std_logic_vector (15 downto 0);
        q : out std_logic_vector (15 downto 0));
end rows;

architecture behav of rows is
begin
  process (clk)
    type table_t is array (0 to 2, 0 to 7) of std_logic_vector (15 downto 0);
    variable tab : table_t := (others => (others => x"5ac3"));
  begin
    if rising_edge (clk) then
      q <= tab (1, addr);
      if we = '1' then
        tab (1, addr) := din;
      end if;
    end if;
  end process;
end behav;
