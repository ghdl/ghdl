--  Array with only one element, whose value is known.
library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity arr04 is
  port (i : in unsigned (7 downto 0);
        o : out unsigned (7 downto 0));
end arr04;

architecture behav of arr04 is
  type arr_t is array (natural range <>) of unsigned (7 downto 0);

  function f (a : unsigned; n : natural) return unsigned is
    variable w : arr_t (0 to n);
  begin
    w := (others => x"b7");
    for j in 0 to n loop
      w (j) := w (j) + 1;
    end loop;
    return a xor w (0);
  end f;
begin
  o <= f (i, 0);
end behav;
