--  Force and release with a force mode.
entity force01 is
end;
architecture a of force01 is
  type nat_vector is array (natural range <>) of natural;
  function sum (a : nat_vector) return natural is
    variable r : natural := 100 * a'length;
  begin
    for i in a'range loop
      r := r + a (i);
    end loop;
    return r;
  end;

  signal s : natural := 1;
  signal r : sum natural := 1;
  signal u : natural := 5;	--  No driver.
  signal count, count_u : natural := 0;
begin
  process
  begin
    wait for 5 ns;
    s <= 2;
    r <= 2;
    wait;
  end process;

  process
  begin
    r <= 10;
    wait;
  end process;

  process
  begin
    wait on s;
    count <= count + 1;
  end process;

  process
  begin
    wait on u'transaction;
    count_u <= count_u + 1;
  end process;

  process
  begin
    wait for 1 ns;
    assert s = 1 and r = 211 severity failure;
    s <= force out 7;
    r <= force out 7;
    u <= force out 7;
    wait for 1 ns;
    assert s = 7 and r = 7 and u = 7 severity failure;
    --  The driving value is hidden by the effective value.
    s <= force in 8;
    r <= force in 8;
    u <= force in 8;
    wait for 1 ns;
    assert s = 8 and r = 8 and u = 8 severity failure;
    s <= release in;
    r <= release in;
    u <= release in;
    wait for 0 ns;
    assert s = 7 and r = 7 and u = 7 severity failure;
    assert s'event and s'last_value = 8 severity failure;
    --  The drivers change at 5 ns.
    wait for 4 ns;
    assert s = 7 and r = 7 severity failure;
    assert count = 3 severity failure;
    s <= release out;
    r <= release out;
    u <= release out;
    wait for 0 ns;
    assert s = 2 report natural'image (s) severity failure;
    assert r = 212 report natural'image (r) severity failure;
    assert u = 5 severity failure;
    wait for 1 ns;
    assert count = 4 and count_u = 4 severity failure;
    --  Only the last force of a cycle is used, so there is no event.
    s <= force 3;
    s <= force 2;
    wait for 1 ns;
    assert s = 2 and count = 4 severity failure;
    wait;
  end process;
end;
