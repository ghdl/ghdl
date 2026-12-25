entity tb_shift01 is
end tb_shift01;

library ieee;
use ieee.std_logic_1164.all;

architecture behav of tb_shift01 is
  signal a : std_logic;
  signal o, p : std_logic_vector (4 downto 0);
begin
  dut: entity work.shift01
    port map (a, o, p);

  process
  begin
    a <= '1';
    wait for 1 ns;
    assert o = "01101" severity failure;
    assert p = "10011" severity failure;
    a <= '0';
    wait for 1 ns;
    assert p = "01100" severity failure;
    wait;
  end process;
end behav;
