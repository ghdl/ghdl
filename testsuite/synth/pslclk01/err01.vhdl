entity err01 is
  port (clk, clk2, a, b : bit);
end;
architecture behav of err01 is
begin
  a1 : assert always (a = '1' -> rose (b, clk2)) @(clk'event and clk = '1');
  a2 : assert always (a = '1' -> fell (b, clk2)) @(clk'event and clk = '1');
  a3 : assert always (a = '1' -> stable (b, clk2)) @(clk'event and clk = '1');
  a4 : assert always (a = '1' -> prev (b, 2, clk2) = '1') @(clk'event and clk = '1');
  a5 : assert always (a = '1' -> stable (b)) @(clk'event and clk = '1');
end;
