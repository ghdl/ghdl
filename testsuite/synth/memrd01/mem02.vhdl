--  The result of the write is read even if it is not kept in the memory.
library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity mem02 is
  port (clk, rst, en, we : in std_logic;
        waddr, raddr : in unsigned (2 downto 0);
        din : in std_logic_vector (7 downto 0);
        o1, o2, o3 : out std_logic_vector (7 downto 0));
end mem02;

architecture behav of mem02 is
  type mem_t is array (0 to 7) of std_logic_vector (7 downto 0);
begin
  process (clk)
    variable m, n : mem_t := (others => x"00");
  begin
    if rising_edge (clk) then
      n := m;
      n (to_integer (waddr)) := din;
      o1 <= n (to_integer (raddr));
      if we = '1' then
        m := n;
      end if;
    end if;
  end process;

  process (clk)
    variable m, n : mem_t := (others => x"00");
  begin
    if rising_edge (clk) then
      n := m;
      n (to_integer (waddr)) := din;
      o2 <= n (to_integer (raddr));
      if we = '0' then
        m := n;
      end if;
    end if;
  end process;

  process (clk)
    variable m, n, q : mem_t := (others => x"00");
  begin
    if rising_edge (clk) then
      n := m;
      if we = '1' then
        m (to_integer (waddr)) := din;
      end if;
      if en = '1' then
        q := n;
      else
        q := m;
      end if;
      o3 <= q (to_integer (raddr));
    end if;
  end process;
end behav;
