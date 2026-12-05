library ieee;
use ieee.math_real.all;

entity repro is end;
architecture test of repro is begin
  process
    constant x : real := 0.5**29;
    variable value : real;
    constant expected : real := 1.862645149230957e-09;
  begin
    value := arctan(x);
    report "ARCTAN(" & real'image(x) &")=" & real'image(value);
    assert abs(value - expected) < 0.0001
      report "ARCTAN returned an invalid result for a valid finite input" severity failure;
    wait;
  end process;
end;
