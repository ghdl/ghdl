library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity tb_arr05 is
end tb_arr05;

architecture behav of tb_arr05 is
  signal i, o1, o2, o3 : unsigned (31 downto 0);
  signal k : natural range 0 to 3;
  signal c : std_logic;
begin
  dut : entity work.arr05
    port map (i => i, k => k, c => c, o1 => o1, o2 => o2, o3 => o3);

  process
  begin
    i <= x"12345678";
    k <= 2;
    c <= '0';
    wait for 1 ns;
    assert o1 = x"12445678" severity failure;
    assert o2 = x"12355678" severity failure;
    assert o3 = x"12355678" severity failure;
    k <= 1;
    c <= '1';
    wait for 1 ns;
    assert o1 = x"12346678" severity failure;
    assert o2 = x"12345778" severity failure;
    assert o3 = x"12343678" severity failure;
    wait;
  end process;
end behav;
