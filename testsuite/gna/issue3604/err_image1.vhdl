entity err_image1 is
end entity err_image1;

architecture sim of err_image1 is
  signal s : bit_vector (0 to 3);
begin
  assert integer'image (0 to 1) = "0";
end architecture sim;
