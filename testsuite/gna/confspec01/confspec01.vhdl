entity leaf is
  port (a : out bit);
end;

architecture behav of leaf is
begin
  a <= '1';
end;

--  The components have a port that doesn't exist in the entity, so a default
--  binding is not possible.
entity confspec01 is
end;

architecture behav of confspec01 is
  component leaf is
    port (a : out bit; extra : out bit := '1');
  end component;

  signal a1, a2, a3, a4, a5, e1, e2, e3, e4, e5 : bit;

  for u1 : leaf use entity work.leaf port map (a => a);
  for others : leaf use entity work.leaf port map (a => a);
begin
  u1 : leaf port map (a1, e1);
  u2 : leaf port map (a2, e2);

  b : block
    for all : leaf use entity work.leaf port map (a => a);
  begin
    u3 : leaf port map (a3, e3);
  end block;

  g : for i in 0 to 0 generate
    for u4 : leaf use entity work.leaf port map (a => a);
  begin
    u4 : leaf port map (a4, e4);
  end generate;

  o : block
    for all : leaf use open;
  begin
    u5 : leaf port map (a5, e5);
  end block;

  process
  begin
    wait for 1 ns;
    assert a1 = '1' and a2 = '1' and a3 = '1' and a4 = '1' severity failure;
    assert a5 = '0' severity failure;
    wait;
  end process;
end;
