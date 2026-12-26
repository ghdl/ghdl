library ieee;
use ieee.std_logic_1164.all;

entity tb_asyncinit01 is
end tb_asyncinit01;

architecture behav of tb_asyncinit01 is
  signal clk, en : std_logic := '0';
  --  Active only during the first delta cycle.
  signal rst : std_logic := '1';
  signal d : std_logic_vector (3 downto 0) := "0110";
  signal q : std_logic_vector (39 downto 0);
begin
  dut : entity work.asyncinit01
    port map (clk, rst, en, d, q);

  process
  begin
    rst <= '0';
    wait for 1 ns;
    assert q = x"80_0000_0000" severity failure;
    clk <= '1';
    wait for 1 ns;
    assert q = x"40_0000_0000" severity failure;
    rst <= '1';
    wait for 1 ns;
    assert q = x"80_0000_0000" severity failure;
    rst <= '0';
    clk <= '0';
    en <= '1';
    wait for 1 ns;
    clk <= '1';
    wait for 1 ns;
    assert q = x"40_0000_0006" severity failure;
    wait;
  end process;
end behav;
