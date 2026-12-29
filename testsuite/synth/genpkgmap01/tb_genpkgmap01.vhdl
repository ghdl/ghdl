entity tb_genpkgmap01 is
end tb_genpkgmap01;

library ieee;
use ieee.std_logic_1164.all;

architecture behav of tb_genpkgmap01 is
  signal i, o : std_logic_vector (5 downto 0);
begin
  dut : entity work.genpkgmap01
    port map (i, o);

  process
  begin
    i <= "001101";
    wait for 1 ns;
    assert o = "110010" severity failure;
    wait;
  end process;
end behav;
