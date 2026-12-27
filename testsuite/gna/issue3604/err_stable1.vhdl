entity err_stable1 is
end entity err_stable1;

architecture sim of err_stable1 is
  signal s : bit_vector (0 to 3);
begin
  assert s'stable (0 to 1);
end architecture sim;
