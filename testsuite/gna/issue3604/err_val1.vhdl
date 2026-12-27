entity err_val1 is
end entity err_val1;

architecture sim of err_val1 is
  signal s : bit_vector (0 to 3);
begin
  assert integer'val (0 to 1) = 0;
end architecture sim;
