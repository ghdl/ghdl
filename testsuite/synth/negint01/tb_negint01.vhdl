entity tb_negint01 is
end tb_negint01;

library ieee;
use ieee.std_logic_1164.all;

architecture behav of tb_negint01 is
  signal addr, prev, back, ahead : std_logic_vector (7 downto 0);
begin
  dut : entity work.negint01
    port map (addr, prev, back, ahead);

  process
  begin
    addr <= x"10";
    wait for 1 ns;
    assert prev = x"0f" and back = x"0c" and ahead = x"15" severity failure;
    addr <= x"00";
    wait for 1 ns;
    assert prev = x"ff" and back = x"fc" and ahead = x"05" severity failure;
    wait;
  end process;
end behav;
