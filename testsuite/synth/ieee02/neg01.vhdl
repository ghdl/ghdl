library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity neg01 is
  port (a : in std_logic_vector (0 downto 0);
        n, b : out std_logic_vector (0 downto 0));
end neg01;

architecture behav of neg01 is
begin
  n <= std_logic_vector (- signed (a));
  b <= std_logic_vector (abs (signed (a)));
end behav;
