entity paren_boolean is
  port (clk, a, b, c : in bit);
end entity;

architecture a of paren_boolean is
begin
  default clock is rising_edge(clk);
  assert always {((a = '1'))[->2]; b = '1'} |=> c = '1';
  assert always {b = '1'; (a = '1' or c = '1')[=2]} |=> c = '1';
  assert always {(a = '1' and b = '1')[*2]} |=> c = '1';
end architecture;
