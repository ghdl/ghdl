library ieee;
use ieee.std_logic_1164.all;

entity inoutreg is
  port (clk, rst, en : std_logic;
        d : std_logic_vector (3 downto 0);
        q : inout std_logic_vector (3 downto 0));
end;

architecture behav of inoutreg is
begin
  process (clk, rst)
  begin
    if rst = '1' then
      q <= "0000";
    elsif rising_edge (clk) then
      if en = '1' then
        q <= d;
      end if;
    end if;
  end process;
end;
