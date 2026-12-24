entity two is
  port (i : in bit; o : out bit);
end;
architecture a of two is
  signal t_x : bit;
begin
  t : block
    signal x : bit;
  begin
    x <= not i;
    t_x <= x xor i;
  end block;
  o <= t_x;
end;
