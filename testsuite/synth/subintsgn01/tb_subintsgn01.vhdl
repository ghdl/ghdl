entity tb_subintsgn01 is
end tb_subintsgn01;

library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

architecture behav of tb_subintsgn01 is
  signal a : signed (7 downto 0);
  signal i : integer range -100 to 100;
  signal o1, o2, o3 : signed (7 downto 0);
begin
  dut: entity work.subintsgn01
    port map (a => a, i => i, o1 => o1, o2 => o2, o3 => o3);

  process
  begin
    a <= to_signed (3, 8);
    i <= 10;
    wait for 1 ns;
    assert o1 = to_signed (-3, 8) severity failure;
    assert o2 = to_signed (2, 8) severity failure;
    assert o3 = to_signed (7, 8) severity failure;

    a <= to_signed (-20, 8);
    i <= -5;
    wait for 1 ns;
    assert o1 = to_signed (20, 8) severity failure;
    assert o2 = to_signed (25, 8) severity failure;
    assert o3 = to_signed (15, 8) severity failure;
    wait;
  end process;
end behav;
