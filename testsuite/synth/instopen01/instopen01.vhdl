entity instopen01_leaf is
  port (a : in bit; o : out bit);
end instopen01_leaf;

architecture behav of instopen01_leaf is
begin
  o <= not a;
end behav;

entity instopen01 is
  port (a : in bit; o1, o2 : out bit);
end instopen01;

--  An instance left open by a configuration specification is a black box.
architecture behav of instopen01 is
  component instopen01_leaf is
    port (a : in bit; o : out bit);
  end component;

  for i1 : instopen01_leaf use entity work.instopen01_leaf;
  for i2 : instopen01_leaf use open;
begin
  i1 : instopen01_leaf port map (a, o1);
  i2 : instopen01_leaf port map (a, o2);
end behav;
