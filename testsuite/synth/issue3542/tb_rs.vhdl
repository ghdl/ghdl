entity tb_rs is
end;

library ieee;
use ieee.std_logic_1164.all;

architecture behav of tb_rs is
  signal a  : std_logic_vector(7 downto 0);
  signal sn : std_logic_vector(4 downto 0);
begin
  dut: entity work.rs
    port map (a, sn);

  process
  begin
    a <= x"88";
    wait for 1 ns;
    assert sn = "11000" severity failure;
    wait;
  end process;
end behav;
