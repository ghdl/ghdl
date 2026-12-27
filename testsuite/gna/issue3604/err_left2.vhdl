entity err_left2 is
end entity err_left2;

architecture sim of err_left2 is
  signal s : bit_vector (0 to 3);
begin
  assert s'left (integer range 0 to 1) = 0;
end architecture sim;
