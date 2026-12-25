library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity tb_conv02 is
end tb_conv02;

architecture behav of tb_conv02 is
  signal b, o3 : bit_vector (5 downto 0);
  signal l : std_logic_vector (0 to 5);
  signal o1, o2 : unsigned (5 downto 0);
begin
  dut : entity work.conv02
    port map (b => b, l => l, o1 => o1, o2 => o2, o3 => o3);

  process
  begin
    b <= "101100";
    l <= "110100";
    wait for 1 ns;
    assert o1 = "101100" severity failure;
    assert o2 = "101100" severity failure;
    assert o3 = "110100" severity failure;
    wait;
  end process;
end behav;
