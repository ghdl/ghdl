--  Named associations in target aggregates.
entity targ is end;
architecture behav of targ is
  type mat is array (natural range <>, natural range <>) of bit;
  type rec is record x : bit; v : bit_vector (1 downto 0); end record;
  type vv is array (natural range <>) of bit_vector (1 downto 0);
  signal a, b, c : bit_vector (7 downto 0);
  signal m : mat (0 to 1, 2 downto 0) := (('1', '0', '0'), ('1', '1', '0'));
  signal p, q, r, s, t, u : bit;
  signal rs : rec;
  signal w, w2 : bit;
  signal e0, e1 : bit_vector (1 downto 0);
  signal ev : vv (4 to 5) := ("01", "10");
  signal clk : bit;
begin
  (0 => b (7), 1 => b (6), 2 => b (5), 3 => b (4),
   4 => b (3), 5 => b (2), 6 => b (1), 7 => b (0)) <= a when clk'event and clk = '1';
  --  unordered
  (3 => c (3), 0 => c (0), 1 => c (1), 2 => c (2)) <= a (3 downto 0);
  (0 => (p, q, r), 1 => (0 => u, 2 => s, 1 => t)) <= m;
  (4 => e0, 5 => (1 => w, 0 => w2)) <= ev;
  process
    variable v0, v1, v2 : bit;
    variable n0, n1, n2, n3, n4, n5 : bit;
  begin
    a <= "11010010"; wait for 1 ns; clk <= '1'; wait for 1 ns;
    assert b = "11010010" report "b" severity failure;
    assert c (3 downto 0) = "0100" report "c" severity failure;
    assert (p & q & r) = "100" and (u & t & s) = "110" severity failure;
    assert e0 = "01" and w = '1' and w2 = '0' severity failure;
    (2 => v2, 0 => v0, 1 => v1) := bit_vector'("110");
    assert (v0 & v1 & v2) = bit_vector'("110") severity failure;
    (1 => (n0, n1, n2), 0 => (2 => n3, 1 => n4, 0 => n5)) := m;
    assert (n0 & n1 & n2) = bit_vector'("110") severity failure;
    assert (n5 & n4 & n3) = bit_vector'("100") severity failure;
    wait;
  end process;
end;
