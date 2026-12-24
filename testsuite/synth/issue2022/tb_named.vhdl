library ieee;
use ieee.std_logic_1164.all;

entity tb_named is
end tb_named;

architecture behav of tb_named is
  signal clk : std_logic := '0';
  signal a, b : std_logic_vector (7 downto 0);
  signal c, d : std_logic_vector (2 downto 0);
begin
  dut : entity work.named port map (clk, a, b, c, d);

  process
  begin
    a <= "11001011";
    wait for 1 ns;
    clk <= '1';
    wait for 1 ns;
    assert b = "11001011" severity failure;
    --  The leftmost value (0) is for index 0.
    assert c = "110" severity failure;
    --  Index 2 is the leftmost.
    assert d = "001" severity failure;
    wait;
  end process;
end behav;
