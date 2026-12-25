--  Abort with a gated clock.
entity abort2 is
  port (clk, en, rst : bit; x, y : bit);
end;

architecture behav of abort2 is
begin
  default clock is (clk'event and clk = '1') and en = '1';

  p_async : assert always ((x = '1' -> y = '1') async_abort (rst = '1'));
  p_next  : assert always ((x = '1' -> next y = '1') async_abort (rst = '1'));
  p_sync  : assert always ((x = '1' -> y = '1') sync_abort (rst = '1'));
end;
