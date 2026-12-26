library ieee;
use ieee.std_logic_1164.all;

entity tb_resizecst01 is
end tb_resizecst01;

architecture behav of tb_resizecst01 is
  signal a : std_logic;
  signal o : std_logic_vector (3 downto 0);
begin
  dut : entity work.resizecst01
    port map (a, o);

  process
  begin
    a <= '0';
    wait for 1 ns;
    assert o = "0010" severity failure;
    a <= '1';
    wait for 1 ns;
    assert o = "0110" severity failure;
    wait;
  end process;
end behav;
