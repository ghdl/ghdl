library ieee;
use ieee.std_logic_1164.all;
use work.extuse_pkg.all;

entity tb_extuse is
end entity;

architecture a of tb_extuse is
  signal clk : std_logic := '0';
  signal o : std_logic;
  signal l : level_t;
begin
  dut : entity work.extuse port map (clk, o, l);

  process
    alias state is << signal .tb_extuse.dut.leaf.state : std_logic >>;
  begin
    for i in 1 to 6 loop
      clk <= '1';
      wait for 1 ns;
      clk <= '0';
      wait for 1 ns;
      assert l = (i * 3) mod 16 report "bad level" severity failure;
      assert o = state report "bad state" severity failure;
    end loop;
    report "done";
    wait;
  end process;
end architecture;
