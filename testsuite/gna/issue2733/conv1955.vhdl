library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity test is
end entity test;
architecture beh of test is
  signal data       : unsigned(11 downto 0);
  signal read_data  : std_logic_vector(15 downto 0);
  subtype t_data    is std_logic_vector(11 downto 8);
begin
  read_data(t_data'range) <= std_logic_vector(data);
  data                    <= unsigned(read_data(t_data'range));
end architecture beh;
