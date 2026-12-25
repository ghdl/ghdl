--  Target aggregates whose elements have a different subtype than the
--  elements of the value.
library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity aggrtarg04 is
  port (a : in natural range 0 to 7;
        b : in natural range 0 to 300;
        o, p, q, r : out natural range 0 to 511);
end aggrtarg04;

architecture rtl of aggrtarg04 is
  type rec_t is record
    a : natural range 0 to 7;
    b : natural range 0 to 300;
  end record;
  type arr_t is array (0 to 1) of natural range 0 to 7;
  signal s : natural range 0 to 300;
  signal t : natural range 0 to 7;
begin
  process (all)
    variable v : rec_t;
    variable i : arr_t;
    variable x : natural range 0 to 300;
    variable y : natural range 0 to 500;
  begin
    v := (a, b);
    (x, y) := v;
    o <= x + y;
    (b => y, a => x) := v;
    p <= y - x + 7;
    i := (a, 7 - a);
    (x, y) := i;
    q <= x * 8 + y;
  end process;

  process (all)
    variable i : arr_t;
  begin
    i := (a, 7 - a);
    (1 => s, 0 => t) <= i;
  end process;

  --  Unary + on an integer.
  r <= +(s * 8) + t;
end rtl;
