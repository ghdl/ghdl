library ieee;
use ieee.std_logic_1164.all;

entity ramports01 is
  port (clk_a, clk_b, we_a, we_b : in std_logic;
        addr_a, addr_b : in natural range 0 to 7;
        d_a, d_b : in std_logic_vector (7 downto 0);
        q : out std_logic_vector (7 downto 0));
end;

--  Two write ports and a read of a fixed word: this is not a RAM, and there
--  is no logic for registers written with two clocks.
architecture behav of ramports01 is
  type mem_t is array (0 to 7) of std_logic_vector (7 downto 0);
  shared variable mem : mem_t;
begin
  port_a : process (clk_a)
  begin
    if rising_edge (clk_a) then
      if we_a = '1' then
        mem (addr_a) := d_a;
      end if;
      q <= mem (0);
    end if;
  end process;

  port_b : process (clk_b)
  begin
    if rising_edge (clk_b) then
      if we_b = '1' then
        mem (addr_b) := d_b;
      end if;
    end if;
  end process;
end;
