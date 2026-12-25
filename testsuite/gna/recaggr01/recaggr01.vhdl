--  Aggregates of literals for records whose size depends on a generic of the
--  package.
package recaggr01_pkg is
  generic (w : natural; procedure count);

  type rec is record
    a : bit_vector (w - 1 downto 0);
    n : natural;
  end record;
  type rec_fixed is record
    n : natural;
    a : bit_vector (31 downto 0);
  end record;
  type rec_nested is record
    r : rec;
    m : natural;
  end record;
  type rec_arr is array (0 to 1) of rec;

  procedure check (r : rec; a : bit_vector; n : natural);
  procedure check (r : rec_fixed; a : bit_vector; n : natural);
end recaggr01_pkg;

package body recaggr01_pkg is
  procedure check (r : rec; a : bit_vector; n : natural) is
  begin
    count;
    assert r.a = a and r.n = n severity failure;
  end check;

  procedure check (r : rec_fixed; a : bit_vector; n : natural) is
  begin
    count;
    assert r.a = a and r.n = n severity failure;
  end check;
end recaggr01_pkg;

entity recaggr01 is
end recaggr01;

architecture behav of recaggr01 is
begin
  process
    variable calls : natural := 0;

    procedure incr is
    begin
      calls := calls + 1;
    end incr;

    package pkg is new work.recaggr01_pkg
      generic map (w => 32, count => incr);

    constant c : pkg.rec := (x"0000_00aa", 1);
    variable v : pkg.rec;
    variable vn : pkg.rec_nested;
    variable va : pkg.rec_arr;
  begin
    pkg.check (c, x"0000_00aa", 1);
    pkg.check (pkg.rec'(x"0000_0004", 3), x"0000_0004", 3);
    pkg.check (pkg.rec'(a => x"0000_0005", n => 4), x"0000_0005", 4);
    pkg.check (pkg.rec'((others => '1'), 5), x"ffff_ffff", 5);
    pkg.check (pkg.rec_fixed'(6, x"0000_0006"), x"0000_0006", 6);

    v := (x"1234_5678", 7);
    pkg.check (v, x"1234_5678", 7);
    vn := ((x"0000_0008", 8), 9);
    pkg.check (vn.r, x"0000_0008", 8);
    assert vn.m = 9 severity failure;
    va := ((x"0000_000a", 10), (x"0000_000b", 11));
    pkg.check (va (0), x"0000_000a", 10);
    pkg.check (va (1), x"0000_000b", 11);

    assert calls = 9 severity failure;
    report "end of test";
    wait;
  end process;
end behav;
