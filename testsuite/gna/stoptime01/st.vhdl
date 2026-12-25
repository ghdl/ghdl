entity st is end st;
architecture a of st is
begin
  process begin
    wait for 10 ns;
    report "event at 10 ns";
    wait for 10 ns;
    report "event at 20 ns";
    wait;
  end process;
end a;
