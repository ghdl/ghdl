--  The elements of the result of a conversion are not those of the operand.
library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity conv02 is
  port (b : in bit_vector (5 downto 0);
        l : in std_logic_vector (0 to 5);
        o1, o2 : out unsigned (5 downto 0);
        o3 : out bit_vector (5 downto 0));
end conv02;

architecture behav of conv02 is
  type my_bits is array (natural range <>) of bit;
begin
  o1 <= unsigned (to_stdlogicvector (b));
  o2 <= unsigned (to_stdulogicvector (b));
  o3 <= bit_vector (my_bits (to_bitvector (l)));
end behav;
