--  The value of the asynchronous reset is assigned in two parts.
library ieee;
use ieee.std_logic_1164.all;

entity asyncinit01 is
  port (clk, rst, en : in std_logic;
        d : in std_logic_vector (3 downto 0);
        q : out std_logic_vector (39 downto 0));
end asyncinit01;

architecture rtl of asyncinit01 is
  signal s : std_logic_vector (39 downto 0) := x"50_0000_0005";
begin
  process (clk, rst)
  begin
    if rst = '1' then
      s <= (others => '0');
      s (39) <= '1';
    elsif rising_edge (clk) then
      s <= s (0) & s (39 downto 1);
      if en = '1' then
        s (3 downto 0) <= d;
      end if;
    end if;
  end process;
  q <= s;
end rtl;
