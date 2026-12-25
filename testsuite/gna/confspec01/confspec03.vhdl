--  Explicit binding only in the configuration declaration.
entity confspec03 is
end;

architecture behav of confspec03 is
  component leaf is
    port (a : out bit; extra : out bit := '1');
  end component;

  signal a1, a2, e1, e2 : bit;
begin
  u1 : leaf port map (a1, e1);

  b : block
  begin
    u2 : leaf port map (a2, e2);
  end block;

  process
  begin
    wait for 1 ns;
    assert a1 = '1' and a2 = '1' severity failure;
    wait;
  end process;
end;

configuration confspec03_cfg of confspec03 is
  for behav
    for u1 : leaf
      use entity work.leaf port map (a => a);
    end for;
    for b
      for all : leaf
        use entity work.leaf port map (a => a);
      end for;
    end for;
  end for;
end;
