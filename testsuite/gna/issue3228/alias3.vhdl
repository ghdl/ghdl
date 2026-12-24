entity alias3 is end;
architecture a of alias3 is
  alias al is work.inst.g1;
begin
  --  Alias as actual.
  u : entity work.e1 generic map (gp => al);
end;
