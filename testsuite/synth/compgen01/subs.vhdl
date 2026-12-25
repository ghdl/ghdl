package pkg is
  function dbl (a : integer) return integer;
end pkg;
package body pkg is
  function dbl (a : integer) return integer is begin return 2 * a; end dbl;
end pkg;

entity sub is
  generic (function f (a : integer) return integer);
  port (i : in integer; o : out integer);
end sub;
architecture a of sub is
begin
  o <= f (i);
end a;

--  Interface procedure.
entity subp is
  generic (procedure p (a : integer; variable r : out integer));
  port (i : in integer; o : out integer);
end subp;
architecture a of subp is
begin
  process (i)
    variable v : integer;
  begin
    p (i, v);
    o <= v;
  end process;
end a;

--  Interface type and subprogram on this type.
entity subt is
  generic (type t; function f (a : t) return t);
  port (i : in t; o : out t);
end subt;
architecture a of subt is
begin
  o <= f (i);
end a;

--  Generics with a default, not in the component.
entity subd is
  generic (function f (a : integer) return integer is work.pkg.dbl);
  port (i : in integer; o : out integer);
end subd;
architecture a of subd is
begin
  o <= f (i);
end a;

entity subb is
  generic (function f (a : integer) return integer is <>);
  port (i : in integer; o : out integer);
end subb;
architecture a of subb is
begin
  o <= f (i);
end a;
