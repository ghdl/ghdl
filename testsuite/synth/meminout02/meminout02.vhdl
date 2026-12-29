--  A word of a constant memory is read and written back in another memory by an
--  inout parameter.
library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity meminout02 is
  port (clk : std_logic;
        en : std_logic;
        waddr, raddr : natural range 0 to 3;
        dout : out unsigned (7 downto 0));
end meminout02;

architecture behav of meminout02 is
  type mem_t is array (0 to 3) of unsigned (7 downto 0);

  procedure incr (val : inout unsigned) is
  begin
    val := val + 1;
  end incr;
begin
  process (clk)
    variable mem : mem_t := (others => x"bc");
  begin
    if rising_edge (clk) then
      dout <= mem (raddr) (2 downto 0) & mem (raddr) (7 downto 3);
      mem := (x"da", x"da", x"da", x"da");
      if en = '1' then
        incr (mem (waddr));
      end if;
    end if;
  end process;
end behav;
