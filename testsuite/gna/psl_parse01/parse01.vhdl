--  Properties whose first operand is a parenthesized boolean.
entity parse01 is
  port (clk : in bit; a, b, c : in boolean; n : in natural);
end parse01;

architecture behav of parse01 is
begin
  default clock is (clk'event and clk = '1');

  p0 : assert always ((a) and (b before c));
  p1 : assert always (((a) xor b) and next c);
  p2 : assert always ((a) xor (b));
  p3 : assert always ((n) + 1 = 2 and (a or b));
  p4 : assert always ((n = 1) = b);
  p5 : assert always (((a) and (b)) or c);
  p6 : assert always ((a and b)[*3]);
  p7 : assert always (((a) and (b))[*3]);
  p8 : assert always (((a) and b) -> next (c));
  p9 : assert always (((a) or b) = c);
  p10 : assert always ((a) nand (b) -> next c);
  p11 : assert always ((a) or (b) |=> c);
  p12 : assert always next[2] ((a) and {b; c});
end behav;
