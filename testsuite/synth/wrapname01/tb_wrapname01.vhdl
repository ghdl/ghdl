library ieee;
use ieee.std_logic_1164.all;

entity tb_wrapname01 is
end tb_wrapname01;

architecture behav of tb_wrapname01 is
  signal wrap, wrap_o, typ_wrap_o2, o, o2 : std_logic_vector (3 downto 0);
begin
  dut : entity work.wrapname01
    port map (wrap => wrap, wrap_o => wrap_o,
              typ_wrap_o2 => typ_wrap_o2, o => o, o2 => o2);

  process
  begin
    wrap <= "0101";
    wrap_o <= "0011";
    typ_wrap_o2 <= "1111";
    wait for 1 ns;
    assert o = "0001" and o2 = "1010" severity failure;

    wrap <= "1110";
    wrap_o <= "0111";
    typ_wrap_o2 <= "1111";
    wait for 1 ns;
    assert o = "0110" and o2 = "0001" severity failure;

    wait;
  end process;
end behav;
