library ieee; use ieee.math_real.all;
entity repro is end entity;
architecture a of repro is
  constant A19_ELAB : real := arctan(2.0 ** (-19));   -- evaluated at elaboration
begin
  process
    variable y : real := 2.0 ** (-19);
  begin
    report "elab   arctan(2**-19) = " & real'image(A19_ELAB);   -- 1.907348632810187e-06 expected
    report "run    arctan(2**-19) = " & real'image(arctan(y));  -- 1.907348632810187e-06 expected
    report "run    arctan(1.0e-9) = " & real'image(arctan(1.0e-9));  -- 1.0e-09 expected
    report "run    ceil(1.0e15+0.5) - 1.0e15 = " & real'image(ceil(1.0e15 + 0.5) - 1.0e15);  -- 1.0 expected
    wait;
  end process;
end architecture;
