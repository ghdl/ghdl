entity psl_or01 is
end;

architecture behav of psl_or01 is
  signal clk : bit;
  signal a, b, c : bit;
begin
  default clock is rising_edge (clk);

  --  A logical operator after parentheses.
  x1 : assert ((a and b) xor c) = '0' or true;
  x2 : assert (a = '0' and b = '0') xor (a = '1' or b = '1');
  x3 : assert always (a = '0' and b = '0') nand (a = '1' or b = '1');

  --  'or' of two sequences.
  s1 : assert always {a = '1'} |=> {b = '1'; b = '1'} or {c = '1'; c = '1'}
    report "s1" severity note;
  s2 : assert always {a = '1'} |=> {{b = '1'; b = '1'} | {c = '1'; c = '1'}}
    report "s2" severity note;

  process
    procedure cyc (va, vb, vc : bit) is
    begin
      a <= va;
      b <= vb;
      c <= vc;
      wait for 5 ns;
      clk <= '1';
      wait for 5 ns;
      clk <= '0';
    end cyc;
  begin
    --  Ok, by b.
    cyc ('1', '0', '0');
    cyc ('0', '1', '0');
    cyc ('0', '1', '1');
    --  Ok, by c.
    cyc ('1', '0', '0');
    cyc ('0', '1', '1');
    cyc ('0', '0', '1');
    --  Failure.
    cyc ('1', '0', '0');
    cyc ('0', '1', '0');
    cyc ('0', '0', '1');
    --  Failure.
    cyc ('1', '0', '0');
    cyc ('0', '0', '0');
    wait;
  end process;
end behav;
