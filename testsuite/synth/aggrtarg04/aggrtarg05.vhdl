--  The range of a target must be checked.
entity aggrtarg05 is
  port (o : out natural);
end aggrtarg05;

architecture rtl of aggrtarg05 is
  type rec_t is record
    a, b : integer;
  end record;

  function f (r : rec_t) return natural
  is
    variable x : integer;
    variable y : integer range 1 to 16;
  begin
    (x, y) := r;
    return x + y;
  end f;

  constant c : natural := f ((3, 0));
begin
  o <= c;
end rtl;
