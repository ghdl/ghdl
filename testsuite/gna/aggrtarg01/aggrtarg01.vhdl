--  Aggregates as targets: elements of unconstrained records, dynamic bounds
--  and nested aggregates.
library ieee;
use ieee.std_logic_1164.all;

entity aggrtarg01 is
  generic (n : natural := 4);
end;

architecture behav of aggrtarg01 is
  type urec is record
    a : std_logic_vector;
    c : std_logic;
  end record;
  type nrec is record
    r : urec;
    i : integer;
  end record;

  signal sv, sw : urec (a (n - 1 downto 0)) := (a => "1001", c => '1');
  signal sa, sb : std_logic_vector (n - 1 downto 0);
  signal sc, sd : std_logic;

  signal ta : std_logic_vector (n - 1 downto 0);
  signal tc : std_logic;
  signal ti : integer;

  procedure ps (signal x : out std_logic_vector;
                signal c : out std_logic; s : urec) is
  begin
    (x, c) <= s;
  end ps;

  procedure pn (signal x : out std_logic_vector;
                signal c : out std_logic;
                signal i : out integer; s : nrec) is
  begin
    ((x, c), i) <= s;
  end pn;
begin
  (sa, sc) <= sv;

  process
    procedure p (variable x : out std_logic_vector;
                 variable c : out std_logic; s : urec) is
    begin
      (c => c, a => x) := s;
    end p;

    variable a4 : std_logic_vector (3 downto 0);
    variable a : std_logic_vector (n - 1 downto 0);
    variable c : std_logic;
    variable v : urec (a (n - 1 downto 0)) := (a => "0110", c => '0');
    variable i : integer;
    variable nv : nrec (r (a (n - 1 downto 0)));
  begin
    --  Static bounds.
    (a4, c) := urec'(a => "0011", c => '1');
    assert a4 = "0011" and c = '1' severity failure;

    --  Dynamic bounds.
    (a, c) := v;
    assert a = "0110" and c = '0' severity failure;

    --  Overlap.
    (a, c) := urec'(a => not a, c => a (1));
    assert a = "1001" and c = '1' severity failure;

    --  Unconstrained target.
    p (a, c, v);
    assert a = "0110" and c = '0' severity failure;

    --  Nested aggregates.
    nv := (r => (a => "1011", c => '1'), i => 5);
    (v, i) := nv;
    assert v.a = "1011" and v.c = '1' and i = 5 severity failure;
    ((a, c), i) := nrec'(r => (a => "0001", c => '0'), i => 6);
    assert a = "0001" and c = '0' and i = 6 severity failure;

    --  Signals.
    (sb, sd) <= urec'(a => "0101", c => '0');
    (sw.a, sw.c) <= v;
    wait for 1 ns;
    assert sa = "1001" and sc = '1' severity failure;
    assert sb = "0101" and sd = '0' severity failure;
    assert sw.a = "1011" and sw.c = '1' severity failure;

    --  Signals, unconstrained target.
    ps (sb, sd, v);
    pn (ta, tc, ti, (r => (a => "0111", c => '1'), i => 9));
    wait for 1 ns;
    assert sb = "1011" and sd = '1' severity failure;
    assert ta = "0111" and tc = '1' and ti = 9 severity failure;
    wait;
  end process;
end;
