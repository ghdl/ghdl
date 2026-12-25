--  A guarded signal can be composite if its elements are resolved.
entity guard01 is
end;
architecture a of guard01 is
  type nat_vector is array (natural range <>) of natural;
  function sum (a : nat_vector) return natural is
    variable r : natural := 100 * a'length;
  begin
    for i in a'range loop
      r := r + a (i);
    end loop;
    return r;
  end;
  type arr is array (0 to 1) of sum natural;
  signal s : arr bus;
  signal r : arr register;
  signal en : boolean := false;
  disconnect s : arr after 1 ns;
begin
  b : block (en)
  begin
    s <= guarded (1, 2);
    r <= guarded (1, 2);
  end block;

  process
  begin
    wait for 1 ns;
    assert s = (0, 0) severity failure;
    en <= true;
    wait for 1 ns;
    assert s = (101, 102) and r = (101, 102) severity failure;
    en <= false;
    wait for 0 ns;
    wait for 0 ns;
    assert s = (101, 102) severity failure;
    wait for 2 ns;
    assert s = (0, 0) and r = (101, 102) severity failure;
    wait;
  end process;
end;
