entity abort1 is
  port (clk, rst : bit; x, y : bit);
end;

architecture behav of abort1 is
begin
  default clock is (clk'event and clk = '1');

  p_async : assert always ((x = '1' -> y = '1') async_abort (rst = '1'));
  p_sync  : assert always ((x = '1' -> y = '1') sync_abort (rst = '1'));
end;
