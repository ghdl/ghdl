package reprint02_pkg is
  type rec is record
    a : integer;
    v : bit_vector;
  end record;

  function gen generic (n : integer) parameter (a, b : bit_vector)
    return bit_vector;

  --  An operator as name of an instance.
  function "+" is new gen generic map (n => 1);

  --  Subtype with the same name as its type.
  package sub is
    subtype rec is reprint02_pkg.rec (v (1 to 2));
  end sub;
end reprint02_pkg;

package body reprint02_pkg is
  function gen generic (n : integer) parameter (a, b : bit_vector)
    return bit_vector is
  begin
    return a;
  end gen;
end reprint02_pkg;

use work.reprint02_pkg.all;

entity reprint02 is
end reprint02;

architecture behav of reprint02 is
  signal s : work.reprint02_pkg.sub.rec;
begin
  process
    variable bv : bit_vector (0 to 1);
  begin
    assert bv'subtype'base'simple_name = "bit_vector" severity failure;
    assert s.v'length = 2 severity failure;
    wait;
  end process;
end behav;
