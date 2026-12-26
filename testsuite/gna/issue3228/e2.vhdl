entity e2 is
  generic (package gp is new work.gen generic map (<>));
end;
architecture a of e2 is
begin
  process
    variable v : gp.t;
  begin
    gp.inc (v);
    report "e2 " & gp.img (v);
    wait;
  end process;
end;
entity tb2 is end;
architecture a of tb2 is begin
  u : entity work.e2 generic map (gp => work.inst.g1);
end;
