package alias_converse_pkg is
  type rec is record
    req : bit;
    ack : bit;
  end record;

  type outer is record
    a : rec;
    b : rec;
  end record;

  view master of rec is
    req : out;
    ack : in;
  end view;

  --  Alias of a converse mode view, and the converse of that alias.
  alias slave is master'converse;
  alias master_again is slave'converse;

  view outer_master of outer is
    a : view master_again;
    b : view slave'converse;
  end view;
end package;

use work.alias_converse_pkg.all;

entity alias_converse_sub is
  port (
    m : view master_again;
    s : view slave;
    o : view outer_master
  );
end entity;

architecture behav of alias_converse_sub is
begin
  m.req <= '1';
  s.ack <= s.req;
  o.a.req <= '1';
  o.b.req <= o.b.ack;
end architecture;

use work.alias_converse_pkg.all;

entity alias_converse is
end entity;

architecture behav of alias_converse is
  signal m, s : rec;
  signal o : outer;
begin
  dut : entity work.alias_converse_sub
    port map (m => m, s => s, o => o);

  process
  begin
    s.req <= '1';
    o.b.ack <= '1';
    wait for 1 ns;
    assert m.req = '1' report "m.req" severity failure;
    assert s.ack = '1' report "s.ack" severity failure;
    assert o.a.req = '1' and o.b.req = '1' report "o" severity failure;
    report "done";
    wait;
  end process;
end architecture;
