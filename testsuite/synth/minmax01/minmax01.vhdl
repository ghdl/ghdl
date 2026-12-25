library ieee;
use ieee.std_logic_1164.all;

entity minmax01 is
  port (i1, i2, i3 : integer range -5 to 9;
        mx, mn : out integer;
        v : std_logic_vector (3 downto 0);
        vm, vn : out std_logic);
end;

architecture behav of minmax01 is
begin
  mx <= maximum (integer_vector'(i1, i2, i3));
  mn <= minimum (integer_vector'(i1, i2, i3));
  vm <= maximum (v);
  vn <= minimum (v);
end;
