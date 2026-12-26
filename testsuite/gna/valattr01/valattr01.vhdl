--  The result of T'val must belong to the range of T.
entity valattr01 is
  generic (n : integer := 2);
end valattr01;

architecture behav of valattr01 is
  type my_int is range -8 to 0;
  function get (n : integer) return my_int is
  begin
    return my_int'val (n) - 4;
  end get;
  constant c : my_int := get (n);
begin
  assert integer (c) = n - 4 severity failure;
end behav;
