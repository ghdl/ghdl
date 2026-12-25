library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity vlog03 is
  port (a, b : in std_logic_vector (3 downto 0);
        orem, omod, omodc, omodn : out std_logic_vector (3 downto 0));
end vlog03;

architecture behav of vlog03 is
begin
  orem <= std_logic_vector (signed (a) rem signed (b));
  omod <= std_logic_vector (signed (a) mod signed (b));
  omodc <= std_logic_vector (to_signed (to_integer (signed (a)) mod 5, 4));
  omodn <= std_logic_vector (to_signed (to_integer (signed (a)) mod (-3), 4));
end behav;
