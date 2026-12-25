entity univ_div01 is end;
architecture behav of univ_div01 is
begin
  process
    variable dt : time := 250 ms;
    variable f : real;
  begin
    --  universal_real / universal_integer (result of time / time)
    f := real (10.0 / (dt / 1 ms));
    assert abs (f - 0.04) < 1.0e-9 severity failure;
    f := real ((dt / 1 ms) * 0.5);
    assert abs (f - 125.0) < 1.0e-9 severity failure;
    f := real (0.5 * (dt / 1 ms));
    assert abs (f - 125.0) < 1.0e-9 severity failure;
    dt := 2 ms;
    f := real (-1.0 / (dt / 1 ms));
    assert abs (f + 0.5) < 1.0e-9 severity failure;
    wait;
  end process;
end;
