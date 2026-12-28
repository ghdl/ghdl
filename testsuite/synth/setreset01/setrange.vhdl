library ieee;
use ieee.std_logic_1164.all;

entity setrange is
  port (clk, rst, s, en : std_logic;
        d : std_logic_vector (3 downto 0);
        q : out std_logic_vector (3 downto 0));
end;

architecture behav of setrange is
begin
  process (clk, rst, s)
  begin
    if rst = '1' then
      q <= "0000";
    elsif s = '1' then
      q (2 downto 1) <= "11";
    elsif rising_edge (clk) then
      q <= d;
    end if;
  end process;
end;
