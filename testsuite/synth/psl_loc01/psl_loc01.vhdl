entity psl_loc01 is
  port (clk : in bit; a, b, c : in boolean);
end;

architecture behav of psl_loc01 is
begin
  default clock is (clk'event and clk = '1');

  a1 : assert always ({c} |=> {a[*]; b}!);
  a2 : assert always (c -> next_event_a!(b)[1 to 2](true));
end;
