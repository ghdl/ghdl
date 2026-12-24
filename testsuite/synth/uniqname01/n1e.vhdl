entity n1e is
  port (i, n2 : in bit; o : out bit);
end;
architecture a of n1e is
  signal n1, n3, inst_4 : bit;
begin
  n1 <= not i;
  n3 <= n1 and n2;
  inst_4 <= n3 xor i;
  o <= not inst_4;
end;
