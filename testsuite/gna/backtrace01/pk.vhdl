package p is
  function f (a, b : integer) return integer;
end;
package body p is
  function f (a, b : integer) return integer is
  begin
    return a / b;
  end;
end;
