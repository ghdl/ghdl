--  The profiles do not match.
entity err1 is
end err1;

architecture behav of err1 is
  function inv (a : bit) return bit is begin return not a; end inv;
  component sub is
    generic (function f (a : bit) return bit);
    port (i : in integer; o : out integer);
  end component;
  signal i, o : integer := 0;
begin
  u : sub generic map (f => inv) port map (i => i, o => o);
end behav;
