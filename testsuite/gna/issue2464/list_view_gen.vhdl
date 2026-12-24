--  Identifier list of mode view elements in an instantiated generic package.
package list_view_gen_pkg is
  generic (type T);

  type rec is record
    req : T;
    ack : T;
  end record;

  type outer is record
    a : rec;
    b : rec;
  end record;

  view master of rec is
    req : out;
    ack : in;
  end view;

  view outer_master of outer is
    a, b : view master;
  end view;
end package;

package list_view_gen_bit is new work.list_view_gen_pkg generic map (T => bit);

use work.list_view_gen_bit.all;

entity list_view_gen is
  port (o : view outer_master);
end entity;

architecture behav of list_view_gen is
begin
  o.a.req <= '1';
  o.b.req <= o.a.ack;
end architecture;
