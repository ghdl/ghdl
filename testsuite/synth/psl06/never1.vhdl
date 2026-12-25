--  The start state of the automaton is not the first one of the list.
entity never1 is
  port (clk : in bit; a, b, c : in boolean);
end never1;

architecture behav of never1 is
begin
  default clock is (clk'event and clk = '1');

  p : assert ((a -> (never {b or a}))
              and ((not a) -> next_event (not b)[2] (a or c)));
end behav;
