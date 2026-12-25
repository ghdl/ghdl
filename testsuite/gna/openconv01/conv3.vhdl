--  Without conversion.
entity conv3_sub is
  generic (g : integer := 3);
  port (i : in natural := 1;
        o : out integer);
end conv3_sub;

architecture behav of conv3_sub is
begin
  o <= i + g;
end behav;

entity conv3 is
end conv3;

architecture behav of conv3 is
  function f (x : integer) return integer is
  begin
    return x + 1;
  end f;
begin
  u : entity work.conv3_sub
    port map (i => 1, o => open);
end behav;
