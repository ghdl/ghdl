-- plain subprogram generics called with named association
package gp5 is
  generic (type t; procedure p (variable a : inout t; b : t); function f (x, y : t) return t);
  procedure q (variable v : inout t; w : t);
end gp5;
package body gp5 is
  procedure q (variable v : inout t; w : t) is
  begin
    p (b => w, a => v);
    v := f (y => w, x => v);
  end q;
end gp5;
entity e5 is
  generic (type t; procedure p (variable a : inout t; b : t); c, d : t);
end;
architecture a of e5 is
begin
  process
    variable v : t := c;
  begin
    p (b => d, a => v);
    p (v, b => d);
    wait;
  end process;
end;
entity tb_subprg is end;
architecture a of tb_subprg is
  procedure add (variable vv : inout integer; ww : integer) is
  begin
    vv := vv + ww;
    report "add" & integer'image (vv);
  end add;
  function minus (l, r : integer) return integer is begin return l - 2 * r; end;
  package i5 is new work.gp5 generic map (t => integer, p => add, f => minus);
begin
  u : entity work.e5 generic map (t => integer, p => add, c => 10, d => 3);
  process
    variable v : integer := 100;
  begin
    i5.q (v, 7);
    assert v = 93 severity failure;
    wait;
  end process;
end;
