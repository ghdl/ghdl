entity restrict01 is
end restrict01;

architecture behav of restrict01 is
  signal clk, x : bit;
begin
  clk <= not clk after 1 ns when now < 6 ns;

  --  Only for formal verification: ignored by a simulation.
  p : restrict {x} @ (clk'event and clk = '1');

  gen : for i in 0 to 1 generate
    q : restrict {x; x} @ (clk'event and clk = '1');
  end generate;
end behav;
