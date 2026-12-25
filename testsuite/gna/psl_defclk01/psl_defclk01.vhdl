--  A default clock declared in an entity applies to the architecture.
library ieee; use ieee.std_logic_1164.all;
entity psl_defclk01_dut is
  port (clk, a, b : in std_logic);
  default clock is rising_edge (clk);
end;
architecture rtl of psl_defclk01_dut is
begin
  assert always a -> next b report "a not followed by b" severity failure;
end;

library ieee; use ieee.std_logic_1164.all;
entity psl_defclk01 is
  generic (good : boolean := true);
end;
architecture t of psl_defclk01 is
  signal clk, a, b : std_logic := '0';
begin
  dut : entity work.psl_defclk01_dut port map (clk, a, b);

  process
  begin
    a <= '1';
    wait for 1 ns;
    clk <= '1';
    wait for 1 ns;
    a <= '0';
    if good then
      b <= '1';
    end if;
    clk <= '0';
    wait for 1 ns;
    clk <= '1';
    wait for 1 ns;
    wait;
  end process;
end;
