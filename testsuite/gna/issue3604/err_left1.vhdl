entity err_left1 is
end entity err_left1;

architecture sim of err_left1 is
  signal s : bit_vector (0 to 3);
begin
  assert s'left (0 to 1) = 0;
end architecture sim;
