--  A signal is active when the same value is assigned to a connected port.
entity activity01_sub is
  port (q : out natural := 2);
end;
architecture a of activity01_sub is
begin
  process
  begin
    q <= 2;
    wait for 1 ns;
    q <= 2;
    wait;
  end process;
end;

package activity01_p is
  type nat_vector is array (natural range <>) of natural;
  function sum (a : nat_vector) return natural;
end;
package body activity01_p is
  function sum (a : nat_vector) return natural is
    variable r : natural := 0;
  begin
    for i in a'range loop
      r := r + a (i);
    end loop;
    return r;
  end;
end;

use work.activity01_p.all;
entity activity01 is
end;
architecture a of activity01 is
  signal s : sum natural := 1;
  signal count : natural := 0;
begin
  u : entity work.activity01_sub port map (s);

  process
  begin
    wait on s'transaction;
    count <= count + 1;
  end process;

  process
  begin
    wait for 2 ns;
    assert count = 2 report natural'image (count) severity failure;
    wait;
  end process;
end;
