--  The subprogram has no default.
entity err2 is
end err2;

architecture behav of err2 is
  component sub is
    port (i : in integer; o : out integer);
  end component;
  signal i, o : integer := 0;
begin
  u : sub port map (i => i, o => o);
end behav;
