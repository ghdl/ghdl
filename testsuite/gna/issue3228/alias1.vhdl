entity alias1 is end;
architecture a of alias1 is
  alias al is work.inst.g1;
  constant k : natural := al.c;
begin
  assert k = 5 severity failure;
end;
