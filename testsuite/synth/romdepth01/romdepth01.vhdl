library ieee;
use ieee.std_logic_1164.all;

entity romdepth01 is
  port (i : in natural range 0 to 1;
        j : in natural range 0 to 3;
        o, p : out std_logic_vector (3 downto 0));
end;

--  A constant array read with addresses of different sizes.
architecture behav of romdepth01 is
  type mem_t is array (0 to 1, 0 to 3) of std_logic_vector (3 downto 0);
  signal s : mem_t := ((x"1", x"2", x"3", x"4"), (x"5", x"6", x"7", x"8"));
begin
  o <= s (i, j);
  p <= s (1, 3 - j);
end;
