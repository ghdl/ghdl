--  Nested components, generate statements, an operator of the interface type,
--  a process in the entity and constrained actual types.
entity leaf is
  generic (type t; function f (a : t) return t);
  port (i : in t; o : out t; eq : out boolean);
end leaf;
architecture a of leaf is
begin
  o <= f (i);
  eq <= i = f (i);
end a;

entity mid is
  generic (type t; function f (a : t) return t);
  port (i : in t; o : out t; eq : out boolean);
begin
  process (i)
    variable v : t;
  begin
    v := f (i);
  end process;
end mid;
architecture a of mid is
  component leaf is
    generic (type t; function f (a : t) return t);
    port (i : in t; o : out t; eq : out boolean);
  end component;
begin
  u : leaf generic map (t => t, f => f) port map (i => i, o => o, eq => eq);
end a;

entity nest is
end nest;

architecture behav of nest is
  component mid is
    generic (type t; function f (a : t) return t);
    port (i : in t; o : out t; eq : out boolean);
  end component;
  component other is
    generic (type t; function f (a : t) return t);
    port (i : in t; o : out t; eq : out boolean);
  end component;
  signal k : integer := 1;
  impure function addk (a : integer) return integer is
  begin
    return a + k;
  end addk;
  function id (a : bit) return bit is begin return a; end id;
  function rev (a : bit_vector) return bit_vector is
    variable r : bit_vector (a'reverse_range);
  begin
    for i in a'range loop r (i) := a (i); end loop;
    return r;
  end rev;

  type int_arr is array (natural range <>) of integer;
  signal i : integer := 4;
  signal o : int_arr (0 to 3);
  signal eqs : boolean_vector (0 to 6);
  signal bi, bo : bit := '1';
  signal vi, vo : bit_vector (3 downto 0) := "0010";
  signal o1, o2 : integer;
begin
  g : for n in 0 to 2 generate
    function addn (a : integer) return integer is
    begin
      return a + n;
    end addn;
  begin
    u : mid generic map (t => integer, f => addn)
      port map (i => i, o => o (n), eq => eqs (n));
  end generate;
  b : block
    for all : other use entity work.leaf;
    function dbl (a : integer) return integer is begin return a * 2; end dbl;
  begin
    u : other generic map (t => integer, f => dbl)
      port map (i => i, o => o1, eq => eqs (3));
    u2 : other generic map (t => bit, f => id)
      port map (i => bi, o => bo, eq => eqs (4));
  end block;
  u3 : mid generic map (t => integer, f => addk)
    port map (i => i, o => o2, eq => eqs (5));
  u4 : mid generic map (t => bit_vector (3 downto 0), f => rev)
    port map (i => vi, o => vo, eq => eqs (6));

  process
  begin
    k <= 10;
    wait for 1 ns;
    i <= 5;
    bi <= '0';
    vi <= "0001";
    wait for 1 ns;
    for n in 0 to 2 loop
      assert o (n) = 5 + n severity failure;
    end loop;
    assert o1 = 10 severity failure;
    assert o2 = 15 severity failure;
    assert bo = '0' severity failure;
    assert vo = "1000" or vo = "0001" severity failure;
    assert eqs (0) and not eqs (1) and not eqs (2) and not eqs (3)
      and eqs (4) and not eqs (5) severity failure;
    report "nest ok";
    wait;
  end process;
end behav;
