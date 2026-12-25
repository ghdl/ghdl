entity tb is
end tb;

architecture behav of tb is
  function inc (a : integer) return integer is begin return a + 1; end inc;
  function dec (a : integer) return integer is begin return a - 1; end dec;
  function inv (a : bit) return bit is begin return not a; end inv;
  function f (a : integer) return integer is begin return a + 100; end f;
  procedure sqr (a : integer; variable r : out integer) is
  begin
    r := a * a;
  end sqr;

  component sub is
    generic (function f (a : integer) return integer);
    port (i : in integer; o : out integer);
  end component;
  component subp is
    generic (procedure p (a : integer; variable r : out integer));
    port (i : in integer; o : out integer);
  end component;
  component subt is
    generic (type t; function f (a : t) return t);
    port (i : in t; o : out t);
  end component;
  component subd is
    port (i : in integer; o : out integer);
  end component;
  component subb is
    port (i : in integer; o : out integer);
  end component;

  signal i : integer := 0;
  signal o1, o2, o3, o4, o5, o6 : integer;
  signal bi, bo : bit;
begin
  u1 : sub generic map (f => inc) port map (i => i, o => o1);
  --  Same component, different subprogram.
  u2 : sub generic map (f => dec) port map (i => i, o => o2);
  u3 : subp generic map (p => sqr) port map (i => i, o => o3);
  u4 : subt generic map (t => integer, f => inc) port map (i => i, o => o4);
  u5 : subt generic map (t => bit, f => inv) port map (i => bi, o => bo);
  u6 : subd port map (i => i, o => o5);
  u7 : subb port map (i => i, o => o6);

  process
  begin
    i <= 4;
    wait for 1 ns;
    assert o1 = 5 report "o1" severity failure;
    assert o2 = 3 report "o2" severity failure;
    assert o3 = 16 report "o3" severity failure;
    assert o4 = 5 report "o4" severity failure;
    assert bo = '1' report "bo" severity failure;
    assert o5 = 8 report "o5" severity failure;
    assert o6 = 104 report "o6" severity failure;
    report "test ok";
    wait;
  end process;
end behav;
