entity err_image2 is
end entity err_image2;

architecture sim of err_image2 is
  signal s : bit_vector (0 to 3);
begin
  assert integer'image (integer range 0 to 1) = "0";
end architecture sim;
