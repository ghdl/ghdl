entity xrefhtml01 is
end;

architecture behav of xrefhtml01 is
  signal ok : boolean := true;
  signal clk : bit;
begin
  --  The conditions are names.
  assert ok;
  assert ok report "failed" severity error;
  -- psl assert always ok @(clk'event and clk = '1');
end behav;
