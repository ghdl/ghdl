entity tb_rows is
end tb_rows;

library ieee;
use ieee.std_logic_1164.all;

architecture behav of tb_rows is
  signal clk, we : std_logic := '0';
  signal addr : natural range 0 to 7 := 0;
  signal din, q : std_logic_vector (15 downto 0);
begin
  dut : entity work.rows
    port map (clk, we, addr, din, q);

  process
    procedure tick is
    begin
      clk <= '0';
      wait for 1 ns;
      clk <= '1';
      wait for 1 ns;
    end tick;
  begin
    addr <= 5;
    tick;
    assert q = x"5ac3" severity failure;
    we <= '1';
    din <= x"1234";
    tick;
    we <= '0';
    tick;
    assert q = x"1234" severity failure;
    addr <= 2;
    tick;
    assert q = x"5ac3" severity failure;
    wait;
  end process;
end behav;
