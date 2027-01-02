entity protect is
end protect;

`protect version = 1
architecture behav of protect is
begin
  `protect author = "me"
  assert false report "hello" severity note;
end behav;
