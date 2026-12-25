entity parse02 is
  port (clk : in bit; a, b : in boolean);
end parse02;

architecture behav of parse02 is
begin
  default clock is (clk'event and clk = '1');

  --  Only a boolean can be repeated.
  p0 : assert always ((a and next b)[*3]);
end behav;
