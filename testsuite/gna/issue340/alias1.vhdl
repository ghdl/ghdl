package pkg_test is
  type test is (foo, bar);
  alias test2 is test;
  alias test is test2;
  subtype small is integer range 0 to 3;
  alias small is small;
end;

use work.pkg_test.all;
entity alias1 is end;
architecture a of alias1 is
  constant c : natural := 5;
  signal s : work.pkg_test.test := foo;
  component comp is port (p : in bit); end component;
  alias comp is comp;
begin
  process
    variable v : test := bar;
    variable n : small := 2;
  begin
    assert v = bar and test'pos (v) = 1 and n = 2 severity failure;
    report "ok";
    wait;
  end process;
end;
