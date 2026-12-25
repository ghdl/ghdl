library ieee; use ieee.std_logic_1164.all;
package conv_arr01_pkg is
  type t1 is array (0 to 2) of std_logic_vector (7 downto 0);
  type t2 is array (5 downto 3) of std_logic_vector (7 downto 0);
end;
