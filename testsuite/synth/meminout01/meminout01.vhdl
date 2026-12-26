--  A word of a memory is both read and written by an inout parameter.
library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity meminout01 is
  port (clk : std_logic;
        en, rd : std_logic;
        waddr, raddr : natural range 0 to 3;
        dout : out unsigned (7 downto 0));
end meminout01;

architecture behav of meminout01 is
  type mem_t is array (0 to 3) of unsigned (7 downto 0);

  procedure incr (val : inout unsigned (7 downto 0)) is
  begin
    val := val + 3;
  end incr;
begin
  process (clk)
    variable mem : mem_t := (x"10", x"21", x"32", x"43");
  begin
    if rising_edge (clk) then
      if en = '1' then
        if rd = '1' then
          dout <= mem (raddr);
        end if;
        incr (mem (waddr));
      end if;
    end if;
  end process;
end behav;
