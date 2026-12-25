--  Without configuration specification, the default binding is an error.
entity confspec02 is
end;

architecture behav of confspec02 is
  component leaf is
    port (a : out bit; extra : out bit := '1');
  end component;

  signal a, e : bit;
begin
  u : leaf port map (a, e);
end;
