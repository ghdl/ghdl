entity bnderr is
end bnderr;

architecture behav of bnderr is
  component comp3 is
    port (x : in bit; y : out integer);
  end component;
  function inc (a : integer) return integer is begin return a + 1; end inc;
  --  Type of x.
  for all : comp3 use entity work.cell
    generic map (t => integer, f => inc)
    port map (i => x, o => y);
  signal b : bit;
  signal o : integer;
begin
  u : comp3 port map (b, o);
end behav;
