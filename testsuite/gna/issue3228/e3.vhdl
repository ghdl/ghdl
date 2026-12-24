--  Port with a type of the package, package used for a sub-instance.
use work.impl.all;
entity e3 is
  generic (package gp is new work.gen generic map (<>); def : natural := gp.c);
  port (o : out gp.t);
end;
architecture a of e3 is
begin
  process
    variable v : gp.t;
  begin
    gp.inc (v);
    gp.inc (v);
    o <= v;
    report "e3 " & gp.img (v) & natural'image (def);
    wait;
  end process;
end;
entity e4 is
  generic (package gp4 is new work.gen generic map (<>));
end;
architecture a of e4 is
  signal s : gp4.t;
begin
  u : entity work.e3 generic map (gp => gp4) port map (o => s);
  process begin
    wait for 1 ns;
    assert gp4.img (s) = "'0''0''1''1'" severity failure;
    wait;
  end process;
end;
entity tb3 is end;
architecture a of tb3 is begin
  u : entity work.e4 generic map (gp4 => work.inst.g1);
end;
