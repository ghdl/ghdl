entity next2 is
  port (clk, a, b : bit);
end next2;

architecture behav of next2 is
begin
  default clock is clk = '1';

  assert always (a = '1' -> next[3] (b = '1'));
  assert always (a = '1' -> next! (b = '1'));
  assert always (a = '1' -> next![2] (b = '1'));
  assert always (a = '1' -> next_a![1 to 2] (b = '1'));
  assert always (a = '1' -> next_e![1 to 2] (b = '1'));
  assert always (a = '1' -> next_event (b = '1') (a = '1'));
  assert always (a = '1' -> next_event! (b = '1')[4] (a = '1'));
  assert always (a = '1' -> next_event_a! (b = '1')[1 to 2] (a = '1'));
  assert always (a = '1' -> next_event_e! (b = '1')[1 to 2] (a = '1'));
end behav;
