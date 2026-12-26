library ieee;
use ieee.std_logic_1164.all;

entity tb_latchinit01 is
end tb_latchinit01;

architecture behav of tb_latchinit01 is
  signal clk, en : std_logic := '0';
  signal d : std_logic_vector (7 downto 0) := x"c3";
  signal q1 : std_logic_vector (7 downto 0);
  signal q2 : std_logic;
  signal q3 : std_logic_vector (39 downto 0);
  signal q4 : integer range -8 to 7;
begin
  dut : entity work.latchinit01
    port map (clk, en, d, q1, q2, q3, q4);

  process
  begin
    wait for 1 ns;
    assert q1 = x"5a" severity failure;
    assert q2 = '1' severity failure;
    assert q3 = x"80_1234_5678" severity failure;
    assert q4 = -3 severity failure;
    clk <= '1';
    wait for 1 ns;
    assert q1 = x"db" severity failure;
    assert q3 = x"80_1234_56c3" severity failure;
    d <= x"3c";
    en <= '1';
    wait for 1 ns;
    en <= '0';
    wait for 1 ns;
    d <= x"00";
    wait for 1 ns;
    assert q1 = x"ff" severity failure;
    assert q2 = '0' severity failure;
    assert q3 = x"3c_3c3c_3cc3" severity failure;
    assert q4 = 5 severity failure;
    wait;
  end process;
end behav;
