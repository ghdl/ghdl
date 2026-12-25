entity port_open01_sub is
  generic (g : string := "hello");
  port (p : string := g;
        q : bit_vector := "101");
end;

architecture behav of port_open01_sub is
begin
  assert p = "hello" severity failure;
  assert q = "101" and q'length = 3 severity failure;
end;

entity port_open01 is
end;

architecture behav of port_open01 is
begin
  --  Unconstrained ports: the bounds are those of the default value, which
  --  refers to a generic of the instance.
  comp : entity work.port_open01_sub port map (p => open, q => open);
  comp2 : entity work.port_open01_sub;
end;
