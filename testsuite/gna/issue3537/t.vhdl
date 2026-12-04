library ieee; use ieee.math_real.all;
entity t is end entity;
architecture a of t is
  constant C1 : real := (-7.5) mod 2.0;
  constant C2 : real := 7.5 mod (-2.0);
begin
  process
    variable x : real := -7.5;
    variable y : real := 2.0;
    variable r1, r2 : real;
  begin
    report "elab " & real'image(C1) & " " & real'image(C2);   -- GHDL: -1.5 1.5
    r1 := x mod y;
    r2 := (-x) mod (-y);
    report "run  " & real'image(r1) & " " & real'image(r2); -- 0.5 -0.5

    assert c1 = 0.5 severity failure;
    assert c2 = -0.5 severity failure;

    assert r1 = 0.5 severity failure;
    assert r2 = -0.5 severity failure;

    wait;
  end process;
end architecture;
