--  Null transactions in other elements than the first one of a waveform.
package nullwave01_p is
  type nat_vector is array (natural range <>) of natural;
  function sum (a : nat_vector) return natural;
  type pair is array (0 to 1) of natural;
  type pair_vector is array (natural range <>) of pair;
  function sum (a : pair_vector) return pair;
end;
package body nullwave01_p is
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

use work.nullwave01_p.all;
entity nullwave01 is
end;
architecture a of nullwave01 is
  signal b : sum natural bus := 0;
  signal r : sum natural register := 0;
  signal p : sum pair bus := (0, 0);
  signal t : natural;
begin
  process
  begin
    b <= 1 after 1 ns, null after 3 ns, 2 after 5 ns;
    r <= 1 after 1 ns, null after 3 ns, 2 after 5 ns;
    p <= (1, 2) after 1 ns, null after 3 ns, (3, 4) after 5 ns;
    wait;
  end process;

  --  The initial value is also resolved when an attribute is used.
  t <= t + 1 when r'transaction'event;

  process
  begin
    wait for 0 ns;
    assert b = 100 and r = 100 and p = (100, 100) severity failure;
    wait for 2 ns;
    assert b = 101 and r = 101 and p = (101, 102) severity failure;
    wait for 2 ns;
    assert b = 0 and r = 101 and p = (0, 0) severity failure;
    wait for 2 ns;
    assert b = 102 and r = 102 and p = (103, 104) severity failure;
    wait;
  end process;
end;
