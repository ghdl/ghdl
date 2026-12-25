library ieee; use ieee.std_logic_1164.all;
entity psl_lit01 is end;
architecture behav of psl_lit01 is
  signal a, b, clk : std_logic := '0'; signal n : natural := 0;
begin
  default clock is rising_edge(clk);
  clk <= not clk after 5 ns when now < 200 ns;
  process (clk) begin if rising_edge (clk) then n <= n + 1; a <= '1' when n = 3 else '0'; b <= '1' when n = 6 else '0'; end if; end process;
  c1 : cover {a; '1'; '1'; b};
  a1 : assert always ({a; '1'; '1'} |=> {b});
end;
