entity slice_range01 is
end;

architecture behav of slice_range01 is
  constant msg : string := "hello world";
  subtype first is positive range 1 to 5;
  constant c1 : string := msg (first) & "!";
  constant c2 : string := msg (positive range 7 to 11) & msg (1 to 2);
begin
  --  Static slices whose range is a subtype indication.
  assert msg (positive range 1 to 5) = "hello" severity failure;
  assert msg (positive range 7 to 11) = "world" severity failure;
  assert c1 = "hello!" severity failure;
  assert c2 = "worldhe" severity failure;
  assert msg (positive range 7 to 6) = "" severity failure;
end;
