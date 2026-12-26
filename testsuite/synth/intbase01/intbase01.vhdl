--  The result of an operator on an integer type can be outside of the range
--  of the type declaration.
entity intbase01 is
  port (n : in natural range 0 to 7;
        o1, o2, o3 : out integer range -200 to 200);
end intbase01;

architecture rtl of intbase01 is
  type small_t is range 0 to 3;
  type neg_t is range -4 to 3;
  type offs_t is range 10 to 20;

  signal x : small_t;
  signal y : neg_t;
  signal z : offs_t;
begin
  x <= small_t (n / 2);
  y <= neg_t (n - 4);
  z <= offs_t (n + 10);

  o1 <= integer (3 + (-x)) + integer (x * 3 - 2);
  o2 <= integer (abs y) + integer (y * y) * integer (-y);
  o3 <= integer (z - 12) * integer (abs (z - 20))
        + integer (-(z - 10) mod 13) + boolean'pos (z + z > 15);
end rtl;
