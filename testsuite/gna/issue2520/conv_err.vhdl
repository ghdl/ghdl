entity conv_err is
end conv_err;

architecture behav of conv_err is
  type small is range 0 to 10;
  type small_vector is array (natural range <>) of small;
begin
  process
    variable i : integer_vector (1 to 3) := (1, 11, 3);
    variable s : small_vector (1 to 3);
  begin
    s := small_vector (i);
    report "should not be reached: " & small'image (s (2));
    wait;
  end process;
end behav;
