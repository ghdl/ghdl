--  Ports that aren't collapsed, of an entity with a generic package.
library ieee;
use ieee.std_logic_1164.all;

package genpkgport01_pkg is
  generic (n : positive);
  subtype slv_t is std_logic_vector (n - 1 downto 0);
end genpkgport01_pkg;

library ieee;
use ieee.std_logic_1164.all;

entity genpkgport01_ent is
  generic (width : positive;
           package p is new work.genpkgport01_pkg generic map (n => width));
  port (i : in p.slv_t;
        j : in bit := '1';
        o1, o2 : out p.slv_t;
        k : out integer);
end genpkgport01_ent;

architecture behav of genpkgport01_ent is
begin
  o1 <= i;
  o2 <= not i;
  k <= 3 when j = '1' else 4;
end behav;

library ieee;
use ieee.std_logic_1164.all;

entity genpkgport01 is
end genpkgport01;

architecture behav of genpkgport01 is
  signal s : std_logic_vector (3 downto 0) := x"5";
  signal r : std_logic_vector (3 downto 0);
  signal k : real;

  function to_real (v : integer) return real is
  begin
    return real (v);
  end to_real;
begin
  dut1 : entity work.genpkgport01_ent
    generic map (width => 4)
    port map (i => s, j => open, o1 => open, o2 => r, to_real (k) => k);

  dut2 : entity work.genpkgport01_ent
    generic map (width => 4)
    port map (i => x"3", o1 => open, o2 => open, k => open);

  process
  begin
    wait for 1 ns;
    assert r = x"a" severity failure;
    assert k = 3.0 severity failure;
    s <= x"c";
    wait for 1 ns;
    assert r = x"3" severity failure;
    wait;
  end process;
end behav;
