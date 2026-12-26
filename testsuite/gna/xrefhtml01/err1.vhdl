--  Syntax error: reserved word as identifier.
entity err1 is
end;

architecture behav of err1 is
  signal protected : bit;
begin
  process
  begin
    wait;
  end process;
end behav;
