--  Unconstrained ports associated individually; the bounds of the actuals
--  are dynamic.
library ieee;
use ieee.std_logic_1164.all;

package indassoc03_pkg is
  type urec is record
    a : std_logic_vector;
    c : std_logic;
  end record;
end;

library ieee;
use ieee.std_logic_1164.all;
use work.indassoc03_pkg.all;

entity indassoc03_sub is
  port (i : in urec;
        o : out urec);
end;

architecture behav of indassoc03_sub is
begin
  o.a <= not i.a;
  o.c <= i.c;

  process
  begin
    wait for 1 ns;
    assert i.a'left = i.a'length - 1 severity failure;
    assert o.a'length = i.a'length severity failure;
    wait;
  end process;
end;

library ieee;
use ieee.std_logic_1164.all;
use work.indassoc03_pkg.all;

entity indassoc03 is
  generic (n : natural := 4);
end;

architecture behav of indassoc03 is
  signal x1, y1 : std_logic_vector (n - 1 downto 0) := (others => '0');
  signal x2, y2 : std_logic_vector (2 * n - 1 downto 0) := (others => '0');
  signal c, d1, d2 : std_logic := '1';
begin
  u1 : entity work.indassoc03_sub
    port map (i.a => x1, i.c => c, o.a => y1, o.c => d1);
  u2 : entity work.indassoc03_sub
    port map (i.a => x2, i.c => c, o.a => y2, o.c => d2);

  process
  begin
    wait for 1 ns;
    assert y1 = "1111" and y2 = "11111111" severity failure;
    assert d1 = '1' and d2 = '1' severity failure;
    wait;
  end process;
end;
