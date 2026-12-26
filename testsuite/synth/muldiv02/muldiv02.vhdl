--  Operands of one bit.
library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity muldiv02 is
  port (a, b : in unsigned (0 downto 0);
        o : out std_logic_vector (6 downto 0));
end muldiv02;

architecture rtl of muldiv02 is
begin
  o (0 downto 0) <= std_logic_vector (a / b);
  o (1 downto 1) <= std_logic_vector (a mod b);
  o (2 downto 2) <= std_logic_vector (a rem b);
  o (3 downto 3) <= std_logic_vector (signed (a) / signed (b));
  o (4 downto 4) <= std_logic_vector (signed (a) mod signed (b));
  o (5 downto 5) <= std_logic_vector (signed (a) rem signed (b));
  o (6 downto 6) <= std_logic_vector (resize (a * b, 1));
end rtl;
