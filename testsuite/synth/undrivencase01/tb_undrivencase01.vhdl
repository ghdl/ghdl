entity tb_undrivencase01 is
end tb_undrivencase01;

library ieee;
use ieee.std_logic_1164.all;

architecture behav of tb_undrivencase01 is
  signal s : std_logic_vector (1 downto 0);
  signal a, b, o : std_logic_vector (3 downto 0);
begin
  dut : entity work.undrivencase01
    port map (s, a, b, o);

  process
  begin
    a <= "1010";
    b <= "0011";
    s <= "00";
    wait for 1 ns;
    assert o = "1010" severity failure;
    s <= "01";
    wait for 1 ns;
    assert o = "0011" severity failure;
    s <= "10";
    wait for 1 ns;
    assert o = "0110" severity failure;
    s <= "11";
    wait for 1 ns;
    assert o = "0110" severity failure;
    wait;
  end process;
end behav;
