--  Aliases of arrays whose element type is unconstrained.
entity aliasbnd01 is
end;

architecture behav of aliasbnd01 is
  type bva is array (natural range <>) of bit_vector;
  subtype sbva is bva (0 to 1)(1 to 3);

  signal s : sbva := ("101", "111");
  signal t : sbva := ("101", "111");
  alias as : bva is s;
  alias at : bva (open)(1 to 3) is t;

  procedure check (f : bva; v : sbva) is
  begin
    assert f'length = 2 and f (1)'length = 3 severity failure;
    assert f = v severity failure;
  end check;
begin
  --  With a direct driver.
  process
  begin
    check (as, ("101", "111"));
    as <= ("001", "110");
    wait for 1 ns;
    check (as, ("001", "110"));
    assert s = sbva'("001", "110") severity failure;
    wait;
  end process;

  --  Without.
  process
    variable x : sbva := ("101", "111");
    alias ax : bva (open)(1 to 3) is x;
  begin
    check (at, ("101", "111"));
    at <= transport ("001", "110") after 1 ns, ("010", "011") after 2 ns;
    wait on at;
    assert now = 1 ns severity failure;
    check (at, ("001", "110"));
    wait on at;
    check (at, ("010", "011"));
    assert t = sbva'("010", "011") severity failure;

    check (ax, ("101", "111"));
    assert ax = x severity failure;
    ax := ("100", "000");
    check (ax, ("100", "000"));
    assert x = sbva'("100", "000") severity failure;
    report "done";
    wait;
  end process;
end behav;
