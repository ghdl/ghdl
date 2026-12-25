--  Default maps from a configuration specification and a configuration.
entity cfg is
end cfg;

architecture behav of cfg is
  function inc (a : integer) return integer is begin return a + 1; end inc;
  function inv (a : bit) return bit is begin return not a; end inv;
  component sub is
    generic (function f (a : integer) return integer);
    port (i : in integer; o : out integer);
  end component;
  component subt is
    generic (type t; function f (a : t) return t);
    port (i : in t; o : out t);
  end component;
  signal i : integer := 0;
  signal o1, o2 : integer;
  signal bi, bo : bit;
  for u1 : sub use entity work.sub;
  for u3 : subt use entity work.subt;
begin
  u1 : sub generic map (f => inc) port map (i => i, o => o1);
  u2 : sub generic map (f => inc) port map (i => i, o => o2);
  u3 : subt generic map (t => bit, f => inv) port map (i => bi, o => bo);

  process
  begin
    i <= 4;
    wait for 1 ns;
    assert o1 = 5 and o2 = 5 and bo = '1' severity failure;
    report "cfg ok";
    wait;
  end process;
end behav;

configuration cfg2 of cfg is
  for behav
    for u2 : sub use entity work.sub (a);
    end for;
  end for;
end cfg2;
