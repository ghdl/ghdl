--  'last_value and 'driving_value of a slice.
package compops02_pkg is
  type arrv is array (natural range <>) of bit_vector;
end;

use work.compops02_pkg.all;

entity compops02 is
  generic (n : natural := 1);
end;

architecture behav of compops02 is
  signal s : bit_vector (3 downto 0) := "1011";
  signal a : arrv (0 to 2)(3 downto 0) := ("1001", "1010", "1100");
  signal d : bit_vector (1 downto 0);

  function last (signal x : arrv) return arrv is
  begin
    return x (1 to 2)'last_value;
  end last;
begin
  d <= s (n downto 0)'last_value;

  process
    variable v : bit_vector (1 downto 0);
  begin
    s (1 downto 0) <= "10";
    a (1 to 2) <= ("0011", "0111");
    wait for 0 ns;
    v := s (1 downto 0)'last_value;
    assert v = "11" and s (n downto 0)'last_value = "11" severity failure;
    v := s (2 downto 1)'last_value;
    assert v = "01" severity failure;
    assert s (n downto 0)'driving_value = "10" severity failure;
    assert last (a) = arrv'("1010", "1100") severity failure;
    wait for 1 ns;
    assert d = "11" severity failure;
    assert s (1 downto 0)'last_value = "11" severity failure;
    report "done";
    wait;
  end process;
end;
