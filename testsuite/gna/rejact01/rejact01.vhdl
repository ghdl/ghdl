--  The rejection of a transaction must not cancel the assignment done by
--  another process in the same delta cycle.
package rejact01_p is
  type nat_vector is array (natural range <>) of natural;
  function sum (a : nat_vector) return natural;
end;
package body rejact01_p is
  function sum (a : nat_vector) return natural is
    variable r : natural := 0;
  begin
    for i in a'range loop
      r := r + a (i);
    end loop;
    return r;
  end;
end;

use work.rejact01_p.all;
entity rejact01 is
end;
architecture a of rejact01 is
  signal s : sum natural := 0;
begin
  process
  begin
    s <= transport 4;
    wait;
  end process;

  process
  begin
    s <= transport 3 after 1 ns;
    s <= 2 after 2 ns;
    wait;
  end process;

  process
  begin
    wait for 0 ns;
    wait for 0 ns;
    assert s = 4 report natural'image (s) severity failure;
    wait for 3 ns;
    assert s = 6 severity failure;
    wait;
  end process;
end;
