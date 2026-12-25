--  The resolution function is called for each signal of the hierarchy: the
--  driving value of a port is one source of its actual.
package resolv04_p is
  type nat_vector is array (natural range <>) of natural;
  function sum (a : nat_vector) return natural;
  subtype rnat is sum natural;
  type pair is array (0 to 1) of natural;
  type pair_vector is array (natural range <>) of pair;
  function sum (a : pair_vector) return pair;
  subtype rpair is sum pair;
end;
package body resolv04_p is
  function sum (a : nat_vector) return natural is
    variable r : natural := 100 * a'length;
  begin
    for i in a'range loop
      r := r + a (i);
    end loop;
    return r;
  end;
  function sum (a : pair_vector) return pair is
    variable r : pair := (others => 100 * a'length);
  begin
    for i in a'range loop
      r (0) := r (0) + a (i)(0);
      r (1) := r (1) + a (i)(1);
    end loop;
    return r;
  end;
end;

use work.resolv04_p.all;
entity resolv04_sub is
  port (n : inout rnat := 1; p : inout rpair := (1, 2));
end;
architecture a of resolv04_sub is
begin
  process
  begin
    wait for 1 ns;
    n <= 3;
    p <= (3, 4);
    wait for 1 ns;
    n <= 3;
    wait;
  end process;
end;

use work.resolv04_p.all;
entity resolv04 is
end;
architecture a of resolv04 is
  signal n : rnat := 5;
  signal p : rpair := (5, 6);
  signal count : natural := 0;
begin
  u : entity work.resolv04_sub port map (n, p);

  process
  begin
    n <= 5;
    p <= (5, 6);
    wait;
  end process;

  process
  begin
    wait on n'transaction;
    count <= count + 1;
  end process;

  process
  begin
    --  200: two sources, 101: the port with one driver
    assert n = 200 + 5 + 101 report natural'image (n) severity failure;
    assert p = (200 + 5 + 101, 200 + 6 + 102) severity failure;
    wait for 1.5 ns;
    assert n = 200 + 5 + 103 severity failure;
    assert p = (200 + 5 + 103, 200 + 6 + 104) severity failure;
    wait for 1 ns;
    --  Also active when the same value is assigned in the instance.
    assert count = 3 report natural'image (count) severity failure;
    wait;
  end process;
end;
