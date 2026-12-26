entity err01 is
  port (a, b : in integer; o : out boolean);
end err01;

architecture behav of err01 is
  type int_array is array (natural range <>) of integer;
  signal x : int_array (1 to 2);
begin
  x <= (a, b);
  o <= x < int_array'(0, 1, 2);
end behav;
