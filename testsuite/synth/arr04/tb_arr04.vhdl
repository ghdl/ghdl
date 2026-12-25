library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity tb_arr04 is
end tb_arr04;

architecture behav of tb_arr04 is
  signal i, o : unsigned (7 downto 0);
begin
  dut : entity work.arr04
    port map (i => i, o => o);

  process
  begin
    i <= x"00";
    wait for 1 ns;
    assert o = x"b8" severity failure;
    i <= x"f1";
    wait for 1 ns;
    assert o = x"49" severity failure;
    wait;
  end process;
end behav;
