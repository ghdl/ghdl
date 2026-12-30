--  An array of memories: all of them are read, one of them is written.
library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity banks is
  port (clk : std_logic;
        we : std_logic;
        sel : unsigned (1 downto 0);
        waddr : unsigned (5 downto 0);
        din : std_logic_vector (7 downto 0);
        raddr : unsigned (5 downto 0);
        q : out std_logic_vector (31 downto 0));
end banks;

architecture behav of banks is
begin
  process (clk)
    type bank_t is array (0 to 63) of std_logic_vector (7 downto 0);
    type banks_t is array (0 to 3) of bank_t;
    variable mem : banks_t;
  begin
    if rising_edge (clk) then
      for i in 0 to 3 loop
        q (8 * i + 7 downto 8 * i) <= mem (i)(to_integer (raddr));
      end loop;
      if we = '1' then
        mem (to_integer (sel))(to_integer (waddr)) := din;
      end if;
    end if;
  end process;
end behav;
