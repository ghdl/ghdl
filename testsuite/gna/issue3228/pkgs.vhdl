package gen is
  generic (type t; procedure inc (variable v : inout t); function img (v : t) return string);
  constant c : natural := 5;
end gen;

package impl is
  type my_t is array (3 downto 0) of bit;
  procedure my_inc (variable v : inout my_t);
  function my_img (v : my_t) return string;
end impl;
package body impl is
  procedure my_inc (variable v : inout my_t) is
  begin
    v := v (2 downto 0) & not v (3);
  end my_inc;
  function my_img (v : my_t) return string is
  begin
    return bit'image (v (3)) & bit'image (v (2)) & bit'image (v (1)) & bit'image (v (0));
  end my_img;
end impl;

package inst is
  package g1 is new work.gen generic map (t => work.impl.my_t, inc => work.impl.my_inc, img => work.impl.my_img);
end inst;
