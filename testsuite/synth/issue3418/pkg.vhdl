library ieee;
use ieee.std_logic_1164.all;

package pkg is
  type vec_array is array (natural range <>) of std_logic_vector(3 downto 0);
  type pair is record
    x : std_logic;
    y : std_logic_vector (0 to 1);
  end record;
  type pair_array is array (natural range <>) of pair;
  type rec is record
    a : vec_array(0 to 1);
    p : pair_array(1 downto 0);
    s : std_logic;
    v : std_logic_vector (2 downto 0);
  end record;
end package;
