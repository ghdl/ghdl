--  Type conversion of a formal associated with open.
entity conv1_sub is
  generic (g : integer := 3);
  port (i : in natural := 1;
        o : out integer);
end conv1_sub;

architecture behav of conv1_sub is
begin
  o <= i + g;
end behav;

entity conv1 is
end conv1;

architecture behav of conv1 is
  function f (x : integer) return integer is
  begin
    return x + 1;
  end f;
begin
  u : entity work.conv1_sub
    port map (i => 1, real (o) => open);
end behav;
