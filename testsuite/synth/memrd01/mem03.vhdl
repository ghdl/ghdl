--  Read after a write in the same cycle, and not directly registered.
library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity mem03 is
  port (clk, rst, en, we : in std_logic;
        waddr, raddr : in unsigned (2 downto 0);
        din : in std_logic_vector (7 downto 0);
        o1, o2, o3 : out std_logic_vector (7 downto 0));
end mem03;

architecture behav of mem03 is
  type mem_t is array (0 to 7) of std_logic_vector (7 downto 0);
  type rmem_t is array (7 downto 0) of std_logic_vector (7 downto 0);
begin
  process (clk)
    variable m : mem_t := (others => x"00");
  begin
    if rising_edge (clk) then
      m (to_integer (waddr)) := din;
      o1 <= not m (to_integer (raddr));
    end if;
  end process;

  --  Several writes.
  process (clk)
    variable m : rmem_t := (others => x"00");
  begin
    if rising_edge (clk) then
      if we = '1' then
        m (to_integer (waddr)) := din;
      end if;
      if en = '1' then
        m (2) := not din;
      end if;
      o2 <= std_logic_vector (unsigned (m (to_integer (raddr))) + 1);
    end if;
  end process;

  --  Partial writes.
  process (clk)
    variable m : mem_t := (others => x"00");
  begin
    if rising_edge (clk) then
      if we = '1' then
        m (to_integer (waddr))(3 downto 0) := din (3 downto 0);
      end if;
      if en = '1' then
        m (to_integer (waddr))(7 downto 4) := din (7 downto 4);
      end if;
      o3 (3 downto 0) <= not m (to_integer (raddr))(3 downto 0);
      o3 (7 downto 4) <= not m (to_integer (raddr))(7 downto 4);
    end if;
  end process;
end behav;
