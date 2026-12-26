entity tb_cmp01 is
end tb_cmp01;

library ieee;
use ieee.std_logic_1164.all;

architecture behav of tb_cmp01 is
  signal o : std_logic_vector (0 to 6);
  signal m : std_logic_vector (3 downto 0);
begin
  dut: entity work.cmp01
    port map (o, m);

  process
  begin
    wait for 1 ns;
    assert o = "0110111" severity failure;
    assert m = "1111" severity failure;
    wait;
  end process;
end behav;
