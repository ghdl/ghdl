library ieee;
use ieee.std_logic_1164.all;

entity ramoffs01 is
  port (clk : in std_logic;
        d : in std_logic_vector (1 downto 0);
        wa, ra : in natural range 0 to 3;
        o : out std_logic_vector (1 downto 0));
end;

--  The bits written and the bits read of a RAM are different.
architecture behav of ramoffs01 is
  type mem_t is array (0 to 3) of std_logic_vector (15 downto 0);
  signal s : mem_t := (others => x"A5C3");
begin
  process (clk)
  begin
    if rising_edge (clk) then
      s (wa) (3 downto 2) <= d;
    end if;
  end process;

  o <= s (ra) (9 downto 8);
end;
