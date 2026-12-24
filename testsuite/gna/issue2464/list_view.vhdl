package list_view_pkg is
  type rec is record
    req : bit;
    ack : bit;
  end record;
  type rec_vector is array (natural range <>) of rec;

  type outer is record
    a : rec;
    b : rec;
    c : rec;
    d : rec;
    v : rec_vector(1 downto 0);
    w : rec_vector(1 downto 0);
  end record;

  view master of rec is
    req : out;
    ack : in;
  end view;

  --  Identifier lists of record and array mode view elements.
  view outer_master of outer is
    a, b : view master;
    c, d : view master'converse;
    v, w : view (master);
  end view;
end package;

use work.list_view_pkg.all;

entity list_view_sub is
  port (o : view outer_master);
end entity;

architecture behav of list_view_sub is
begin
  o.a.req <= '1';
  o.b.req <= o.a.ack;
  o.c.ack <= '1';
  o.d.ack <= o.c.req;
  o.v(0).req <= '1';
  o.v(1).req <= '0';
  o.w(0).req <= '0';
  o.w(1).req <= '1';
end architecture;

use work.list_view_pkg.all;

entity list_view is
end entity;

architecture behav of list_view is
  signal o : outer;
begin
  dut : entity work.list_view_sub
    port map (o => o);

  process
  begin
    o.a.ack <= '1';
    o.c.req <= '1';
    wait for 1 ns;
    assert o.a.req = '1' and o.b.req = '1' report "o.a/o.b" severity failure;
    assert o.c.ack = '1' and o.d.ack = '1' report "o.c/o.d" severity failure;
    assert o.v(0).req = '1' and o.v(1).req = '0' report "o.v" severity failure;
    assert o.w(0).req = '0' and o.w(1).req = '1' report "o.w" severity failure;
    report "done";
    wait;
  end process;
end architecture;
