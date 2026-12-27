entity err_val2 is
end entity err_val2;

architecture sim of err_val2 is
  signal s : bit_vector (0 to 3);
begin
  assert integer'val (integer range 0 to 1) = 0;
end architecture sim;
