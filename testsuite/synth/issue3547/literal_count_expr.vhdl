library ieee;
use ieee.std_logic_1164.all;

entity literal_count_expr is
  port (clk, a, b : in std_logic);
end entity;

architecture rtl of literal_count_expr is
  constant count_c : natural := 3;
begin
  default clock is rising_edge(clk);

  assert always {a[*2]} |=> b;
  assert always {a[*count_c * 2]} |=> b;
  assert always {a[*2 + 1 * 2]} |=> b;
  assert always {a[*2 ** 2 to 6]} |=> b;
  assert always {a[*1 to 4 / 2]} |=> b;
  assert always {a[*1 + count_c]} |=> b;
  assert always {a[=2 * 2]} |=> b;
  assert always {a[=1 to 2 + 1]} |=> b;
  assert always {a[->2 mod 3]} |=> b;
  assert always {a[->1 to 2 + 1]} |=> b;
end architecture;
