--  External names whose elements are wider than one bit.
package compops03_pkg is
  type en is (a0, a1, a2);
  type arr2 is array (natural range <>, natural range <>) of en;
end;

use work.compops03_pkg.all;

entity compops03_sub is
end;

architecture behav of compops03_sub is
  signal x : arr2 (0 to 1, 0 to 1);
begin
end;

use work.compops03_pkg.all;

entity compops03 is
end;

architecture behav of compops03 is
  subtype arr2c is arr2 (0 to 1, 0 to 1);
begin
  u : entity work.compops03_sub;

  process
    constant v : arr2c := ((a1, a1), (a0, a2));
  begin
    <<signal u.x : arr2c>> <= force v;
    wait for 1 ns;
    assert <<signal u.x : arr2c>> = v severity failure;
    report "done";
    wait;
  end process;
end;
