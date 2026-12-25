--  Memory written and read under the same condition.
library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity mem01 is
  port (clk, rst, en, we : in std_logic;
        waddr, raddr : in unsigned (2 downto 0);
        din : in std_logic_vector (7 downto 0);
        o1, o2, o3 : out std_logic_vector (7 downto 0));
end mem01;

architecture behav of mem01 is
  type mem_t is array (0 to 7) of std_logic_vector (7 downto 0);
begin
  process (clk)
    variable m : mem_t := (others => x"00");
  begin
    if rising_edge (clk) then
      if en = '1' then
        m (to_integer (waddr)) := din;
        o1 <= m (to_integer (raddr));
      end if;
    end if;
  end process;

  process (clk)
    variable m : mem_t := (others => x"00");
  begin
    if rising_edge (clk) then
      if rst = '1' then
        o2 <= x"00";
      elsif en = '1' then
        if we = '1' then
          m (to_integer (waddr)) := din;
        end if;
        o2 <= m (to_integer (raddr));
      end if;
    end if;
  end process;

  process (clk)
    variable m : mem_t := (others => x"00");
  begin
    if rising_edge (clk) and en = '1' then
      m (to_integer (waddr)) := din;
      o3 <= m (to_integer (raddr));
    end if;
  end process;
end behav;
