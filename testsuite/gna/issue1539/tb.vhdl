entity tb is
end tb;

architecture behav of tb is
  type rec is record
    v : bit_vector (0 to 7);
    n : natural;
  end record;

  signal a, b : bit_vector (7 downto 0);
  signal n : natural;

  --  A procedure that suspends, with an unconstrained parameter.
  procedure check (signal v : in bit_vector; e1, e2 : bit_vector (0 to 7)) is
  begin
    wait for 1 ns;
    assert v'length = 8 severity failure;
    assert v = e1 report "bad value (1)" severity failure;
    wait for 2 ns;
    assert v = e2 report "bad value (2)" severity failure;
  end check;

  procedure check_rec (signal r : in rec; e : bit_vector (0 to 7)) is
  begin
    wait for 3 ns;
    assert r.v = e report "bad value (3)" severity failure;
    assert r.n = 5 report "bad value (4)" severity failure;
  end check_rec;
begin
  a <= x"a5", x"3c" after 2 ns;
  b <= x"f0", x"96" after 2 ns;
  n <= 1, 5 after 2 ns;

  process
  begin
    --  x"a5" = 1010_0101, x"3c" = 0011_1100
    check (v (0) => a (1),
           v (1 to 3) => a (6 downto 4),
           v (4 to 7) => a (4 downto 1),
           e1 => "00100010",
           e2 => "00111110");
    report "part 1 ok";
    wait;
  end process;

  process
  begin
    check_rec (r.v (0 to 3) => b (3 downto 0),
               r.v (4 to 7) => b (7 downto 4),
               r.n => n,
               e => x"69");
    report "part 2 ok";
    wait;
  end process;
end behav;
