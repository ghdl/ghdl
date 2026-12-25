entity tb_neg01 is
end tb_neg01;

library ieee;
use ieee.std_logic_1164.all;

architecture behav of tb_neg01 is
  signal a, n, b : std_logic_vector (0 downto 0);
begin
  dut: entity work.neg01
    port map (a, n, b);

  process
  begin
    a <= "0";
    wait for 1 ns;
    assert n = a and b = a severity failure;
    a <= "1";
    wait for 1 ns;
    assert n = a and b = a severity failure;
    wait;
  end process;
end behav;
