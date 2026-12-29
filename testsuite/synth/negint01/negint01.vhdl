library ieee;
use ieee.std_logic_1164.all;
use ieee.std_logic_unsigned.all;

entity negint01 is
  port (addr : std_logic_vector (7 downto 0);
        prev, back, ahead : out std_logic_vector (7 downto 0));
end negint01;

architecture behav of negint01 is
  constant step : integer := -4;
begin
  prev <= addr + (-1);
  back <= step + addr;
  ahead <= addr - (-5);
end behav;
