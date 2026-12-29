--  Instances of a generic package in the declarative part of subprograms.
package palette is
  generic (limit : natural := 3);
  type hue is (amber, teal, plum);
  type span is range 0 to 100 units u; k = 10 u; end units;
  type swatch is record h : hue; n : natural range 0 to limit; end record;
end package;

package body palette is
end package body;

entity subpkginst01 is
end;

architecture behav of subpkginst01 is
  function describe (x : natural) return string is
    package p is new work.palette generic map (limit => x);
    variable s : p.swatch := (p.teal, x);
    constant d : p.span := 2 p.k;
  begin
    return p.hue'image (s.h) & " " & integer'image (s.n) & " "
      & p.span'image (d) & " " & p.hue'image (p.hue'value ("plum"));
  end function;

  procedure check (x : natural) is
    package p is new work.palette generic map (limit => x);
    constant s : p.swatch := (p.plum, x);
  begin
    assert s.n = x severity failure;
  end procedure;

  procedure check_wrapped (x : natural) is
    package wrap is
      package p is new work.palette generic map (limit => x);
    end package;
    constant s : wrap.p.swatch := (wrap.p.amber, x);
  begin
    assert s.n = x severity failure;
  end procedure;
begin
  process
  begin
    check (2);
    check (7);
    check_wrapped (2);
    check_wrapped (7);
    assert describe (4) = "teal 4 20 u plum" severity failure;
    wait;
  end process;
end;
