--  Function conversion of a formal associated with open.
entity conv2_sub is
  generic (g : integer := 3);
  port (i : in natural := 1;
        o : out integer);
end conv2_sub;

architecture behav of conv2_sub is
begin
  o <= i + g;
end behav;

entity conv2 is
end conv2;

architecture behav of conv2 is
  function f (x : integer) return integer is
  begin
    return x + 1;
  end f;
begin
  u : entity work.conv2_sub
    port map (i => 1, f (o) => open);
end behav;
