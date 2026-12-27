--  'delayed of a slice.
package delayed04_pkg is
  type arrv is array (natural range <>) of bit_vector;
end;

use work.delayed04_pkg.all;

entity delayed04 is
  generic (n : natural := 1);
end;

architecture behav of delayed04 is
  signal s : bit_vector (3 downto 0) := "1011";
  signal a : arrv (0 to 2)(3 downto 0) := ("1001", "1010", "1100");
begin
  process
  begin
    wait for 5 ns;
    s <= "0100";
    a (1 to 2) <= ("0011", "0111");
    wait for 1 ns;
    assert s (n downto 0)'delayed (2 ns) = "11" severity failure;
    assert s (3 downto 2)'delayed (2 ns) = "10" severity failure;
    assert a (1 to n + 1)'delayed (2 ns) = arrv'("1010", "1100")
      severity failure;
    wait for 1 ns;
    assert s (n downto 0)'delayed (2 ns) = "00" severity failure;
    assert s (3 downto 2)'delayed (2 ns) = "01" severity failure;
    assert a (1 to n + 1)'delayed (2 ns) = arrv'("0011", "0111")
      severity failure;
    report "done";
    wait;
  end process;
end;
