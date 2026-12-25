--  Rounding of reals when the last digit to remove is 5.
use std.textio.all;
library ieee; use ieee.std_logic_1164.all;
entity realround01 is
end;
architecture a of realround01 is
begin
  process
    variable l : line;
  begin
    --  Exactly between two values: round to even.
    assert to_string (2.75, 1) = "2.8" severity failure;
    assert to_string (-2.75, 1) = "-2.8" severity failure;
    assert to_string (0.25, 1) = "0.2" severity failure;
    assert to_string (1.375, 2) = "1.38" severity failure;
    assert to_string (1.125, 2) = "1.12" severity failure;
    --  0.05 is a little bit more than 5.0e-2, 0.95 is a little bit less.
    assert to_string (0.05, 1) = "0.1" severity failure;
    assert to_string (0.95, 1) = "0.9" severity failure;
    assert to_string (9.96, 1) = "10.0" severity failure;
    write (l, 0.75, right, 5, 1);
    assert l.all = "  0.8" report l.all severity failure;

    --  'W' is converted to 'X', not to 'Z'.
    assert to_hstring (std_logic_vector'("W")) = "X" severity failure;
    assert to_hstring (std_logic_vector'("WWWWZZZZ")) = "XZ" severity failure;
    assert to_ostring (std_logic_vector'("WWWZZZ")) = "XZ" severity failure;
    wait;
  end process;
end;
