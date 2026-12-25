--  Processes of an entity that call a generic subprogram, which is declared
--  in the instantiating architecture or generate statement.
entity ent is
  generic (function f (a : integer) return integer;
           procedure res (v : integer));
  port (i : in integer);
begin
  process (i)
  begin
    res (f (i));
  end process;
end ent;

architecture a of ent is
begin
end a;

entity tb is
end tb;

architecture behav of tb is
  signal k : integer := 7;
  signal i : integer := 1;
  shared variable sum : integer := 0;

  impure function addk (a : integer) return integer is
  begin
    return a + k;
  end addk;

  procedure acc (v : integer) is
  begin
    sum := sum + v;
  end acc;
begin
  u : entity work.ent generic map (f => addk, res => acc) port map (i);

  g : for n in 1 to 2 generate
    impure function addn (a : integer) return integer is
    begin
      return a + 100 * n + k;
    end addn;
  begin
    u : entity work.ent generic map (f => addn, res => acc) port map (i);
  end generate;

  process
  begin
    wait for 1 ns;
    --  8 + 108 + 208
    assert sum = 324 report integer'image (sum) severity failure;
    i <= 2;
    wait for 1 ns;
    --  9 + 109 + 209
    assert sum = 324 + 327 report integer'image (sum) severity failure;
    wait;
  end process;
end behav;
