package inner_pkg is
  generic (W : positive := 8);
  type t is array (natural range <>) of bit;
  function "+" (l : t; r : bit) return t;
end package;

package body inner_pkg is
  function "+" (l : t; r : bit) return t is
  begin
    return l (l'left - 1 downto l'right) & r;
  end function;
end package body;

package outer_pkg is
  generic (package ip is new work.inner_pkg generic map (<>));
  use ip.all;                                  -- makes ip's "+" visible
  function top (a : bit_vector) return bit_vector;
end package;

package body outer_pkg is
  function top (a : bit_vector) return bit_vector is
    variable v : t(a'range) := t(a);
  begin
    v := v + '1';  -- infix operator of the formal package
    return bit_vector(v);
  end function;
end package body;

package inner_inst is new work.inner_pkg generic map (W => 8);
package outer_inst is new work.outer_pkg generic map (ip => work.inner_inst);

entity bug1 is
  port (a : in bit_vector(7 downto 0); y : out bit_vector(7 downto 0));
end entity;

use work.outer_inst.all;
architecture rtl of bug1 is
begin
  y <= top(a);
end architecture;
