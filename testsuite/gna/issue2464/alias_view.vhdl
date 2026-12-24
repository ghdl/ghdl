package alias_view_pkg is
  type rec is record
    req : bit;
    ack : bit;
  end record;
  type rec_vector is array (natural range <>) of rec;

  type outer is record
    a : rec;
    b : rec;
    v : rec_vector(1 downto 0);
  end record;

  view master of rec is
    req : out;
    ack : in;
  end view;

  alias master_alias is master;
  alias slave_alias is master_alias'converse;

  view outer_master of outer is
    a : view master_alias;
    b : view slave_alias;
    v : view (master_alias);
  end view;
end package;

use work.alias_view_pkg.all;

entity alias_view_sub is
  port (
    m : view master_alias;
    s : view master_alias'converse;
    v : view (master_alias) of rec_vector(1 downto 0);
    o : view outer_master
  );
end entity;

architecture behav of alias_view_sub is
begin
  m.req <= '1';
  s.ack <= s.req;
  v(0).req <= '1';
  v(1).req <= '0';
  o.a.req <= '1';
  o.b.ack <= '1';
  o.v(0).req <= '1';
  o.v(1).req <= '1';
end architecture;

use work.alias_view_pkg.all;

entity alias_view is
end entity;

architecture behav of alias_view is
  signal m, s : rec;
  signal v : rec_vector(1 downto 0);
  signal o : outer;
begin
  dut : entity work.alias_view_sub
    port map (m => m, s => s, v => v, o => o);

  process
  begin
    s.req <= '1';
    wait for 1 ns;
    assert m.req = '1' report "m.req" severity failure;
    assert s.ack = '1' report "s.ack" severity failure;
    assert v(0).req = '1' and v(1).req = '0' report "v" severity failure;
    assert o.a.req = '1' and o.b.ack = '1' report "o" severity failure;
    assert o.v(0).req = '1' and o.v(1).req = '1' report "o.v" severity failure;
    report "done";
    wait;
  end process;
end architecture;
