package gp is
  generic (type t; n : integer);
  procedure put (v : t);
end package gp;

package body gp is
  procedure put (v : t) is
    variable x : t;
  begin
    x := v;
    report "put ok, n = " & integer'image (n);
  end procedure put;
end package body gp;

package inst is new work.gp
  generic map (t => integer range 0 to 255, n => 3);

entity repro is
  generic (val : integer := 255);
end entity repro;

architecture sim of repro is
  package real_inst is new work.gp
    generic map (n => 4, t => real range 0.0 to 1.0);
begin
  process
    variable v : integer;
  begin
    real_inst.put (0.5);
    v := val;
    work.inst.put (v);
    wait;
  end process;
end architecture sim;
