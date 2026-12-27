entity err_val3 is
end entity err_val3;

architecture sim of err_val3 is
  signal s : bit_vector (0 to 3);
begin
  assert integer'val (natural) = 0;
end architecture sim;
