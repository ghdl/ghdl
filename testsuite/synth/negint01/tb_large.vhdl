entity tb_large is
end tb_large;

library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

architecture behav of tb_large is
  signal a, sum : unsigned (31 downto 0);
begin
  dut : entity work.large
    port map (a, sum);

  process
  begin
    a <= x"00000001";
    wait for 1 ns;
    assert sum = x"b2d05e01" severity failure;
    wait;
  end process;
end behav;
