entity tb_board is
end tb_board;

library ieee;
use ieee.std_logic_1164.all;

architecture behav of tb_board is
  signal b1, b2, led : std_logic := '0';
begin
  dut : entity work.board port map (b1, b2, led);

  process
  begin
    wait for 1 ns;
    assert led = '0' severity failure;
    b1 <= '1';
    wait for 1 ns;
    assert led = '1' severity failure;
    b2 <= '1';
    wait for 1 ns;
    assert led = '0' severity failure;
    b1 <= '0';
    b2 <= '0';
    wait for 1 ns;
    assert led = '0' severity failure;
    b1 <= '1';
    b2 <= '1';
    wait for 1 ns;
    assert led = '1' severity failure;
    wait;
  end process;
end behav;
