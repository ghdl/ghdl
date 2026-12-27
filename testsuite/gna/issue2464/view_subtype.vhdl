--  The subtype indication after 'of' is shared by the interface and its mode view indication: only one of them owns it.
package view_subtype_pkg is
  type bus_t is record
    req  : bit;
    data : bit_vector;
  end record;
  type buses_t is array (natural range <>) of bus_t;

  view master of bus_t is
    req  : out;
    data : in;
  end view;
end package;

package view_subtype_gen is
  generic (width : positive);

  use work.view_subtype_pkg.all;

  component comp is
    port (
      a, b : view master of bus_t(data(width - 1 downto 0));
      c    : view (master'converse) of buses_t(1 downto 0)(data(width - 1 downto 0))
    );
  end component;
end package;

package view_subtype_inst is new work.view_subtype_gen generic map (width => 4);

use work.view_subtype_pkg.all;

entity view_subtype_sub is
  port (
    a, b : view master of bus_t(data(3 downto 0));
    c    : view (master'converse) of buses_t(1 downto 0)(data(3 downto 0))
  );
end entity;

architecture behav of view_subtype_sub is
begin
  a.req <= '1';
  b.req <= c(0).req;
  gen : for i in c'range generate
    c(i).data <= "1010";
  end generate;
end architecture;

entity view_subtype is
end entity;

use work.view_subtype_pkg.all;

architecture behav of view_subtype is
  signal a, b : bus_t(data(3 downto 0));
  signal c    : buses_t(1 downto 0)(data(3 downto 0));
begin
  dut : entity work.view_subtype_sub port map (a => a, b => b, c => c);

  c(0).req <= '1';
  c(1).req <= '0';

  process
  begin
    wait for 1 ns;
    assert a.req = '1' report "a" severity failure;
    assert b.req = '1' report "b" severity failure;
    assert c(1).data = "1010" report "c" severity failure;
    wait;
  end process;
end architecture;
