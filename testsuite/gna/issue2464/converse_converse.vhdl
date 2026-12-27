--  The converse of a converse mode view name: V'converse'converse has the modes of V.
package converse_converse_pkg is
  type bus_t is record
    req  : bit;
    data : natural;
    ack  : bit;
  end record;

  view master of bus_t is
    req  : out;
    data : out;
    ack  : in;
  end view;

  alias master_again is master'converse'converse;

  type pair_t is record
    l : bus_t;
    r : bus_t;
  end record;

  view pair_master of pair_t is
    l : view master'converse'converse;
    r : view master'converse'converse'converse;
  end view;
end package;

use work.converse_converse_pkg.all;

entity converse_converse_master is
  port (
    b : view master'converse'converse of bus_t;
    p : view pair_master
  );
end entity;

architecture behav of converse_converse_master is
begin
  b.req    <= '1';
  b.data   <= 42 when b.ack = '1' else 0;
  p.l.req  <= '1';
  p.l.data <= 7 when p.l.ack = '1' else 0;
  p.r.ack  <= p.r.req;
end architecture;

use work.converse_converse_pkg.all;

entity converse_converse_slave is
  port (
    b : view master_again'converse;
    p : view pair_master'converse
  );
end entity;

architecture behav of converse_converse_slave is
begin
  b.ack    <= b.req;
  p.l.ack  <= p.l.req;
  p.r.req  <= '1';
  p.r.data <= 9 when p.r.ack = '1' else 0;
end architecture;

entity converse_converse is
end entity;

use work.converse_converse_pkg.all;

architecture behav of converse_converse is
  signal b : bus_t;
  signal p : pair_t;
begin
  m : entity work.converse_converse_master port map (b => b, p => p);
  s : entity work.converse_converse_slave port map (b => b, p => p);

  process
  begin
    wait for 1 ns;
    assert b.data = 42 report "b" severity failure;
    assert p.l.data = 7 report "p.l" severity failure;
    assert p.r.data = 9 report "p.r" severity failure;
    wait;
  end process;
end architecture;
