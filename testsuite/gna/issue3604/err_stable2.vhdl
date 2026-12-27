entity err_stable2 is
end entity err_stable2;

architecture sim of err_stable2 is
  signal s : bit_vector (0 to 3);
begin
  assert s'stable (integer range 0 to 1);
end architecture sim;
