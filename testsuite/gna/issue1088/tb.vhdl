entity tb is
end tb;

architecture behav of tb is
  constant c : string := "3.33";

  procedure check (s : string; v : real) is
  begin
    assert real'value (s) = v
      report s & ": get " & real'image (real'value (s))
           & " instead of " & real'image (v)
      severity failure;
  end check;
begin
  process
  begin
    check (c, 3.33);
    check ("-0.1", -0.1);
    check ("4.9e-324", 4.9e-324);
    check ("1.0e-310", 1.0e-310);
    check ("1.0e-310", 1.0e-300 * 1.0e-10);
    check ("2.2250738585072014e-308", 2.2250738585072014e-308);
    check ("1.7976931348623157e308", 1.7976931348623157e308);
    check ("1.0e-400", 0.0);
    --  Large integer parts.
    check ("12345678901.5", 12345678901.5);
    check ("12_345_678_901", 12345678901.0);
    check ("123456789012345678901234567890e-20", 1234567890.123456789012);
    --  Exact ties are rounded to even.
    check ("9007199254740993", 9007199254740992.0);
    check ("9007199254740995", 9007199254740996.0);
    check ("9007199254740993.0000000000000000001", 9007199254740994.0);
    assert 9007199254740995.0 = 9007199254740996.0 severity failure;
    --  The exponent is a power of the base.
    check ("16#1.8#e2", 384.0);
    check ("2#0.0011#e4", 3.0);
    wait;
  end process;
end behav;
