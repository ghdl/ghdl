--  Check the cycles of the failures of properties starting with next.
entity next02 is
end next02;

architecture behav of next02 is
  --  Cycle:                         0    1    2    3    4    5    6    7
  constant bv : bit_vector := (     '1', '1', '0', '0', '1', '0', '0', '1');
  signal clk : bit;
  signal b : boolean;
  signal cyc : natural;
begin
  process
  begin
    for i in bv'range loop
      cyc <= i;
      b <= bv (i) = '1';
      wait for 5 ns;
      clk <= '1';
      wait for 5 ns;
      clk <= '0';
    end loop;
    wait;
  end process;

  default clock is (clk'event and clk = '1');

  p0 : assert always (next (not b)) report "p0 " & natural'image (cyc);
  p1 : assert always (next[2] (not b)) report "p1 " & natural'image (cyc);
  p2 : assert always (next_a[2 to 3] (not b))
    report "p2 " & natural'image (cyc);
  p3 : assert always (true -> next (not b)) report "p3 " & natural'image (cyc);
  p4 : assert next (not b) report "p4 " & natural'image (cyc);
end behav;
