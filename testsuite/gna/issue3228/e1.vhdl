entity e1 is
  generic (package gp is new work.gen generic map (<>));
end;
architecture a of e1 is
  signal s : gp.t;
begin
  process
    variable v : gp.t;
  begin
    v := s;
    gp.inc (v);
    s <= v;
    wait for 1 ns;
    report "e1 " & gp.img (s) & natural'image (gp.c);
    assert gp.img (s) = "'0''0''0''1'" severity failure;
    wait;
  end process;
end;
entity tb1 is end;
architecture a of tb1 is begin
  u : entity work.e1 generic map (gp => work.inst.g1);
end;
