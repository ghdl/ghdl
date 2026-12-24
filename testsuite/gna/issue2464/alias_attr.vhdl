package alias_attr_pkg is
  type rec is record
    p : bit;
    n : bit;
  end record;
  type rec_vector is array (natural range <>) of rec;

  view out_view of rec is
    p : out;
    n : out;
  end view;
  alias in_view is out_view'converse;

  alias rec_element is rec_vector'element;
end package;

use work.alias_attr_pkg.all;

package alias_attr_redecl is
  --  Homographs of use-visible aliases of attribute names.
  alias in_view is out_view'converse;
  alias rec_element is rec;
end package;

entity alias_attr is
  port (
    --  Expanded name of an alias of an attribute name.
    i : view work.alias_attr_pkg.in_view;
    o : view work.alias_attr_pkg.out_view
  );
end entity;

architecture behav of alias_attr is
begin
  o.p <= i.p;
  o.n <= i.n;
end architecture;
