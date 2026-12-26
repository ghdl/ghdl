--  The value of a real is not known.
entity err1 is
  port (i : in bit; o : out integer);
end err1;

architecture behav of err1 is
  signal r : real;
begin
  r <= 1.0 when i = '1' else 0.0;
  o <= integer (r);
end behav;
