library ieee;
use ieee.std_logic_1164.all;

entity tb_ramoffs01 is
end;

architecture behav of tb_ramoffs01 is
  signal clk : std_logic := '0';
  signal d, o : std_logic_vector (1 downto 0);
  signal wa, ra : natural range 0 to 3;
begin
  dut : entity work.ramoffs01
    port map (clk, d, wa, ra, o);

  process
  begin
    for k in 0 to 7 loop
      d <= "10";
      wa <= k mod 4;
      ra <= (k + 1) mod 4;
      wait for 1 ns;
      assert o = "01" severity failure;
      clk <= '1';
      wait for 1 ns;
      clk <= '0';
      wait for 1 ns;
    end loop;
    wait;
  end process;
end;
