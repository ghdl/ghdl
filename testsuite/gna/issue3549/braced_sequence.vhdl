entity braced_sequence is
  port (clk, a, b, c : in bit);
end entity;

architecture a of braced_sequence is
begin
  default clock is rising_edge(clk);
  assert always {{a = '1'; b = '1'}[->2]} |=> c = '1';
  assert always {{a = '1'; b = '1'}[=2]} |=> c = '1';
end architecture;
