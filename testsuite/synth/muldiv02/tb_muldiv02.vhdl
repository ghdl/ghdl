library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity tb_muldiv02 is
end tb_muldiv02;

architecture behav of tb_muldiv02 is
  signal a, b : unsigned (0 downto 0) := "1";
  signal o : std_logic_vector (6 downto 0);
begin
  dut : entity work.muldiv02
    port map (a, b, o);

  process
  begin
    wait for 1 ns;
    assert o = "1001001" severity failure;
    a <= "0";
    wait for 1 ns;
    assert o = "0000000" severity failure;
    wait;
  end process;
end behav;
