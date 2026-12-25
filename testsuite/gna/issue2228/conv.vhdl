--  The conversion functions change the length and the type of the elements.
package conv_pkg is
  subtype small is bit_vector (4 downto 0);
  type int_arr is array (natural range <>) of integer;
  subtype wide is int_arr (1 to 8);
  function widen (p : small) return wide;
  function narrow (p : wide) return small;
end conv_pkg;

package body conv_pkg is
  function widen (p : small) return wide is
    variable res : wide := (others => 7);
  begin
    for i in small'range loop
      res (i + 1) := bit'pos (p (i));
    end loop;
    return res;
  end widen;

  function narrow (p : wide) return small is
    variable res : small;
  begin
    for i in small'range loop
      if p (i + 1) = 1 then
        res (i) := '1';
      end if;
    end loop;
    return res;
  end narrow;
end conv_pkg;

use work.conv_pkg.all;

entity conv_sub is
  port (i : in int_arr;
        o : out int_arr);
end conv_sub;

architecture behav of conv_sub is
begin
  assert i'left = 1 and i'right = 8 severity failure;
  assert o'left = 1 and o'right = 8 severity failure;
  o <= i;

  process
  begin
    wait for 1 ns;
    assert i = (0, 1, 0, 1, 1, 7, 7, 7) severity failure;
    wait;
  end process;
end behav;

use work.conv_pkg.all;

entity conv is
end conv;

architecture behav of conv is
  signal s : small := "11010";
  signal r : small;
begin
  dut : entity work.conv_sub
    port map (i => widen (s), narrow (o) => r);

  process
  begin
    wait for 2 ns;
    assert r = "11010" severity failure;
    s <= "00111";
    wait for 0 ns;
    wait for 0 ns;
    wait for 0 ns;
    wait for 0 ns;
    assert r = "00111" severity failure;
    report "end of test";
    wait;
  end process;
end behav;
