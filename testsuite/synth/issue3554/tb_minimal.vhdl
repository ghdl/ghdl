entity tb_minimal is
end tb_minimal;

library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

architecture behav of tb_minimal is
  signal a : unsigned(32 downto 0) := (others => '0');
  signal b : unsigned(33 downto 0) := (others => '0');
  signal q : std_logic;
begin
  dut: entity work.minimal
    port map (a, b, q);

  process
  begin
    a <= '0' & x"0000_0000";
    b <= "00" & x"0000_0000";
    wait for 1 ns;
    assert q = '0' severity failure;

    a(31 downto 0) <= x"0000_0001";
    wait for 1 ns;
    assert q = '1' severity failure;
    
    wait;
  end process;
end behav;
