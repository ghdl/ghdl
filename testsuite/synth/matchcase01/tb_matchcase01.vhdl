entity tb_matchcase01 is
end tb_matchcase01;

library ieee;
use ieee.std_logic_1164.all;

architecture behav of tb_matchcase01 is
  signal s : std_ulogic;
  signal b : bit_vector (1 downto 0);
  signal o, p, q : std_ulogic_vector (1 downto 0);
begin
  dut : entity work.matchcase01
    port map (s, b, o, p, q);

  process
  begin
    s <= '1';
    b <= "10";
    wait for 1 ns;
    assert o = "01" and p = "01" and q = "01" severity failure;
    s <= '0';
    b <= "01";
    wait for 1 ns;
    assert o = "10" and p = "10" and q = "10" severity failure;
    b <= "11";
    wait for 1 ns;
    assert p = "11" severity failure;
    wait;
  end process;
end behav;
