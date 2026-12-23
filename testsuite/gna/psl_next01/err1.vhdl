entity err1 is
  port (clk, a, b : bit);
end err1;

architecture behav of err1 is
begin
  default clock is clk = '1';

  --  Must be 'to'.
  assert always (a = '1' -> next_a[1:2] (b = '1'));
end behav;
