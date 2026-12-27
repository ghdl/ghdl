entity err_conv is
end entity err_conv;

architecture sim of err_conv is
  signal s : bit_vector (0 to 3);
begin
  assert integer (integer range 0 to 1) = 0;
end architecture sim;
