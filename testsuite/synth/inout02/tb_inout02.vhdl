library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity tb_inout02 is
end tb_inout02;

architecture behav of tb_inout02 is
  signal clk, rst : std_logic := '0';
  signal o, p, q : std_logic_vector (3 downto 0);
begin
  dut: entity work.inout02
    port map (clk, rst, o, p, q);

  process
    procedure pulse is
    begin
      wait for 1 ns;
      clk <= '1';
      wait for 1 ns;
      clk <= '0';
    end pulse;
  begin
    rst <= '1';
    pulse;
    rst <= '0';
    for i in 0 to 20 loop
      assert o = std_logic_vector (to_unsigned ((5 + 3 * i) mod 16, 4))
        severity failure;
      assert p = o severity failure;
      assert q = o severity failure;
      pulse;
    end loop;
    wait;
  end process;
end behav;
