library ieee;
use ieee.std_logic_1164.all;

entity tb_inoutopen01 is
end;

architecture behav of tb_inoutopen01 is
  signal x, q : std_logic;
begin
  dut : entity work.inoutopen01
    port map (x, q);

  process
  begin
    x <= '1';
    wait for 1 ns;
    assert q = '1' severity failure;
    x <= '0';
    wait for 1 ns;
    assert q = '0' severity failure;
    wait;
  end process;
end;
