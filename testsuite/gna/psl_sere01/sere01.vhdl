--  Check the cycles of the failures of properties using sequences.
entity sere01 is
end sere01;

architecture behav of sere01 is
  --  Cycle:                         0    1    2    3    4    5    6    7
  constant av : bit_vector := (     '1', '0', '1', '0', '0', '0', '0', '0');
  constant bv : bit_vector := (     '0', '1', '0', '1', '0', '0', '0', '0');
  constant cv : bit_vector := (     '0', '0', '1', '1', '0', '1', '1', '1');
  signal clk : bit;
  signal a, b, c : boolean;
  signal cyc : natural;
begin
  process
  begin
    for i in av'range loop
      cyc <= i;
      a <= av (i) = '1';
      b <= bv (i) = '1';
      c <= cv (i) = '1';
      wait for 5 ns;
      clk <= '1';
      wait for 5 ns;
      clk <= '0';
    end loop;
    wait;
  end process;

  default clock is (clk'event and clk = '1');

  --  The empty word is accepted by a[*], so c must always be true.
  p0 : assert always {{a[*]} | {b; b}} |=> c
    report "p0 " & natural'image (cyc);

  --  A repeated sequence: 'a;b' ends at cycles 1 and 3.
  p1 : assert always {{a; b}[+]} |=> c report "p1 " & natural'image (cyc);

  --  a[*];b is not matched by a alone: it ends at cycles 1 and 3.
  p2 : assert always {not c; {a[*]; b}[*2]} |=> false
    report "p2 " & natural'image (cyc);
  p3 : assert {{a[*]; b}[*]; c and not b} |-> false
    report "p3 " & natural'image (cyc);

  --  Two identical branches in a fusion.
  p4 : assert always {{{b} | {b}} : {c; not c}} |-> false
    report "p4 " & natural'image (cyc);

  --  Cannot match: the lengths are different.
  p5 : assert {{a} && {a[*2]}} report "p5 " & natural'image (cyc);

  --  Nested repetition.
  p6 : assert always {b; {{c[*]}[*]}; a} |-> false
    report "p6 " & natural'image (cyc);

  --  Different lengths: from cycle 0, (not b)[+] ends only at cycle 0.  It
  --  must not restart at cycle 2, when not b is true again.
  p7 : assert {{(not b)[+]} & {a; true}} |-> false
    report "p7 " & natural'image (cyc);
  p8 : assert {{(not b)[+]} & {a; b; c}} |=> false
    report "p8 " & natural'image (cyc);
  p9 : assert {{(not b)[+]} & {a; b}} |=> false
    report "p9 " & natural'image (cyc);
end behav;
