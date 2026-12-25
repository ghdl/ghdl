entity err1 is
  port (clk, a, b, c : bit);
end;

architecture behav of err1 is
begin
  default clock is rising_edge (clk);

  --  Not in the simple subset.
  s1 : assert always (a = '1' -> next b = '1') or (b = '1' -> next c = '1');
end behav;
