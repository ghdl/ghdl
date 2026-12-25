entity tb_conf01 is
end tb_conf01;

library ieee;
use ieee.std_logic_1164.all;

architecture behav of tb_conf01 is
  signal a : ieee.std_logic_arith.unsigned (3 downto 0);
  signal s : ieee.std_logic_arith.signed (3 downto 0);
  signal k : natural range 0 to 7;
  signal q : natural range 0 to 15;
  signal o : std_logic_vector (4 downto 0);
begin
  dut: entity work.conf01
    port map (a, k, s, o, q);

  process
  begin
    a <= "0110";
    k <= 7;
    wait for 1 ns;
    assert ieee.std_logic_arith."=" (s, -1) severity failure;
    assert o = "01101" severity failure;
    assert q = 6 severity failure;
    wait;
  end process;
end behav;
