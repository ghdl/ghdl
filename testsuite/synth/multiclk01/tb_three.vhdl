entity tb_three is
end tb_three;

library ieee;
use ieee.std_logic_1164.all;

architecture behav of tb_three is
  signal c1, c2, c3, en : std_logic := '0';
  signal d1 : std_logic_vector (3 downto 0) := "0001";
  signal d2 : std_logic_vector (3 downto 0) := "0110";
  signal d3 : std_logic_vector (3 downto 0) := "1111";
  signal q : std_logic_vector (3 downto 0);
begin
  dut : entity work.three port map (c1, c2, c3, en, d1, d2, d3, q);

  process
  begin
    c2 <= '1';
    wait for 1 ns;
    c1 <= '1';
    wait for 1 ns;
    assert q = "0001" severity failure;
    c3 <= '1';
    wait for 1 ns;
    assert q = "1110" severity failure;
    c2 <= '0';
    wait for 1 ns;
    assert q = "1110" severity failure;
    c1 <= '0';
    c2 <= '1';
    c3 <= '0';
    en <= '1';
    wait for 1 ns;
    assert q = "1110" severity failure;
    c2 <= '0';
    wait for 1 ns;
    assert q = "0110" severity failure;
    c1 <= '1';
    c3 <= '1';
    wait for 1 ns;
    assert q = "0001" severity failure;
    wait;
  end process;
end behav;
