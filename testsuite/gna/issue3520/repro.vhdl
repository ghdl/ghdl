library ieee;
use ieee.math_real.all;
entity repro is end;
architecture test of repro is begin
  process
    variable value : real;
    constant expected : real := -19.113827924512310780;
  begin
    value := arcsinh(-100000000.0);
    report "ARCSINH(-100000000)=" & real'image(value);
    assert abs(value - expected) < 0.0001
      report "ARCSINH returned an invalid result for a valid finite input" severity failure;
    wait;
  end process;
end;
