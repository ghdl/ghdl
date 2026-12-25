--  Arrays indexed by std_ulogic.
library ieee;
use ieee.std_logic_1164.all;

entity logicidx01 is
  port (a, b, d : in std_logic;
        x, z : out std_logic;
        y, w : out std_logic_vector (1 downto 0));
end logicidx01;

architecture behav of logicidx01 is
  type table1 is array (std_ulogic) of std_logic;
  constant inv : table1 := ('0' => '1', '1' => '0', others => 'X');

  type table2 is array (std_ulogic, std_ulogic) of std_logic;
  constant xor2 : table2 := ('0' => ('0' => '0', '1' => '1', others => 'X'),
                             '1' => ('0' => '1', '1' => '0', others => 'X'),
                             others => (others => 'X'));

  type table3 is array (std_ulogic range '0' to 'Z')
    of std_logic_vector (1 downto 0);
  constant enc : table3 := ("10", "01", "11");
begin
  x <= inv (a);
  z <= xor2 (a, b);
  y <= enc (a);

  process (a, d)
    variable v : table1;
  begin
    v := (others => '0');
    v (a) := d;
    w <= v ('1') & v ('0');
  end process;
end behav;
