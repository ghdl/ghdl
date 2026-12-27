library ieee;
use ieee.std_logic_1164.all;

entity ramrows01 is
  port (clk_a, clk_b, we_a, we_b : in std_logic;
        addr_a, addr_b : in natural range 0 to 7;
        d_a, d_b : in std_logic_vector (15 downto 0);
        q : out std_logic_vector (15 downto 0));
end;

--  A two dimension table with constant row indexes and an initial value,
--  split into one memory per row.
architecture behav of ramrows01 is
  type mem_t is array (0 to 2, 7 downto 0) of std_logic_vector (15 downto 0);
  shared variable mem : mem_t := (others => (others => x"12ab"));
begin
  port_a : process (clk_a)
  begin
    if rising_edge (clk_a) then
      if we_a = '1' then
        mem (2, addr_a) := d_a;
      end if;
      q <= mem (1, addr_a);
    end if;
  end process;

  port_b : process (clk_b)
  begin
    if rising_edge (clk_b) then
      if we_b = '1' then
        mem (2, addr_b) := d_b;
      end if;
    end if;
  end process;
end;
