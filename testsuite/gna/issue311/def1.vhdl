package util is
  function minus (a, b : integer) return integer;
  function minus (a : integer) return integer;
  function minus (a, b : bit_vector) return integer;
end;
package body util is
  function minus (a, b : integer) return integer is begin return a - b; end;
  function minus (a : integer) return integer is begin return -a; end;
  function minus (a, b : bit_vector) return integer is begin return a'length; end;
end;
use work.util.all;
package gen is
  generic (
    type T;
    function "-" (a : T) return T is <>;
    function sub (a, b : integer) return integer is "-";
    function neg (a : integer) return integer is minus;
    function dif (a, b : integer) return integer is work.util.minus);
  function calc (a : T; b, c : integer) return integer;
  function m (a : T) return T;
end;
package body gen is
  function calc (a : T; b, c : integer) return integer is
  begin return sub (b, c) * 100 + neg (b) * 10 + dif (c, b); end;
  function m (a : T) return T is begin return -a; end;
end;
entity def1 is end;
architecture a of def1 is
  function mul (a, b : integer) return integer is begin return a * b; end;
  package p is new work.gen generic map (T => integer);
  package q is new work.gen generic map (T => integer, sub => mul);
begin
  process begin
    assert p.calc (1, 7, 3) = 400 - 70 - 4 severity failure;
    assert q.calc (1, 7, 3) = 2100 - 70 - 4 severity failure;
    assert p.m (4) = -4 severity failure;
    report "ok";
    wait;
  end process;
end;
