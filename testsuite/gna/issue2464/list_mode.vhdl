package list_mode_pkg is
  type rec is record
    req : bit;
    data : bit;
    ack : bit;
  end record;

  view master of rec is
    req, data : out;
    ack : in;
  end view;
end package;

use work.list_mode_pkg.all;

entity list_mode_sub is
  port (m : view master);
end entity;

architecture behav of list_mode_sub is
begin
  m.req <= '1';
  m.data <= m.ack;
end architecture;

use work.list_mode_pkg.all;

entity list_mode is
end entity;

architecture behav of list_mode is
  signal s : rec;
begin
  dut : entity work.list_mode_sub
    port map (m => s);

  process
  begin
    s.ack <= '1';
    wait for 1 ns;
    assert s.req = '1' report "s.req" severity failure;
    assert s.data = '1' report "s.data" severity failure;
    report "done";
    wait;
  end process;
end architecture;
