entity alias2 is
end;

architecture behav of alias2 is
begin
  p1 : process
    alias al is p1;
  begin
    wait;
  end process;
end;
