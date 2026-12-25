--  The value of a port without driver is the default value of the associated
--  inner port.
package portdef02_p is
  type nv is array (natural range <>) of natural;
  function rsum (a : nv) return natural;
end;
package body portdef02_p is
  function rsum (a : nv) return natural is
    variable r : natural := 0;
  begin
    for i in a'range loop
      r := r + a (i);
    end loop;
    return r;
  end;
end;

entity portdef02_b is
  port (x : out natural := 3);
end;
architecture a of portdef02_b is
begin
end;

entity portdef02_a is
  port (s : out natural := 2);
end;
architecture a of portdef02_a is
begin
  u : entity work.portdef02_b port map (x => s);
  process
  begin
    assert s = 3 severity failure;
    wait for 1 ns;
    assert s = 3 severity failure;
    wait;
  end process;
end;

use work.portdef02_p.all;
entity portdef02 is
end;
architecture a of portdef02 is
  signal t : rsum natural := 9;
  signal v : integer;
  signal w : natural;
begin
  u1 : entity work.portdef02_a port map (s => t);
  u2 : entity work.portdef02_a port map (integer (s) => v);
  u3 : entity work.portdef02_a port map (s => w);
  process
  begin
    assert t = 3 and v = 3 and w = 3 severity failure;
    report "ok";
    wait;
  end process;
end;
