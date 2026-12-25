--  Explicit maps in configurations for an entity with interface types.
entity cell is
  generic (type t; function f (a : t) return t; n : natural := 1);
  port (i : in t; o : out t; e : out boolean);
end cell;

architecture a of cell is
begin
  o <= f (i);
  e <= n = 3;
end a;

entity bnd is
end bnd;

architecture behav of bnd is
  component comp is
    generic (type tt; function ff (a : tt) return tt);
    port (ii : in tt; oo : out tt; ee : out boolean);
  end component;
  --  Concrete component.
  component comp2 is
    port (x : in integer; y : out integer; z : out boolean);
  end component;

  type rec is record
    a, b : integer;
  end record;
  function inc (a : integer) return integer is begin return a + 1; end inc;
  function swap (a : rec) return rec is begin return (a.b, a.a); end swap;

  for all : comp use entity work.cell
    generic map (t => tt, f => ff, n => 3)
    port map (i => ii, o => oo, e => ee);
  for c2 : comp2 use entity work.cell
    generic map (t => integer, f => inc)
    port map (i => x, o => y, e => z);

  signal i, o, o2, o3 : integer := 4;
  signal ri, ro : rec := (1, 2);
  signal e1, e2, e3, e4 : boolean;
begin
  c0 : comp generic map (tt => integer, ff => inc) port map (i, o, e1);
  c1 : comp generic map (tt => rec, ff => swap) port map (ri, ro, e2);
  c2 : comp2 port map (i, o2, e3);
  c3 : comp2 port map (i, o3, e4);

  process
  begin
    wait for 1 ns;
    assert o = 5 and o2 = 5 and o3 = 5 severity failure;
    assert ro = (2, 1) severity failure;
    assert e1 and e2 and not e3 and e4 severity failure;
    report "bnd ok";
    wait;
  end process;
end behav;

configuration bnd_cfg of bnd is
  for behav
    for c3 : comp2
      use entity work.cell
        generic map (t => integer, f => inc, n => 3)
        port map (i => x, o => y, e => z);
    end for;
  end for;
end bnd_cfg;
