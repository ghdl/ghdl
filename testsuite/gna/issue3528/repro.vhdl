package gp is
  generic (impure function get return integer);
  procedure show;
end package gp;

package body gp is
  procedure show is
    variable v : integer;
  begin
    report "get = " & integer'image(get);
    v := get;
    assert v = 42 severity failure;
    assert get = 42 severity failure;
  end procedure show;
end package body gp;

package src_pkg is
  impure function value return integer;
end package src_pkg;

package body src_pkg is
  impure function value return integer is
  begin
    return 42;
  end function value;
end package body src_pkg;

package inst is new work.gp generic map (get => work.src_pkg.value);

entity repro is
end entity repro;

architecture sim of repro is
begin
  process
  begin
    work.inst.show;
    wait;
  end process;
end architecture sim;
