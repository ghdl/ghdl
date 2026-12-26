library ieee;
use ieee.std_logic_1164.all;

entity tb_latchcst01 is
end tb_latchcst01;

architecture behav of tb_latchcst01 is
  signal clk, rst : std_logic := '0';
  signal d : std_logic_vector (7 downto 0) := x"5a";
  signal q1 : std_logic_vector (31 downto 0);
  signal q2 : std_logic_vector (7 downto 0);
begin
  dut : entity work.latchcst01
    port map (clk, rst, d, q1, q2);

  process
  begin
    rst <= '1';
    wait for 1 ns;
    assert q1 = x"0000_4500" severity failure;
    assert q2 = x"3c" severity failure;
    rst <= '0';
    wait for 1 ns;
    clk <= '1';
    wait for 1 ns;
    assert q1 = x"005a_45a5" severity failure;
    assert q2 = x"38" severity failure;
    wait;
  end process;
end behav;
