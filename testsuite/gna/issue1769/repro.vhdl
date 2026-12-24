entity repro is
end repro;

architecture behav of repro is
  signal s : bit;
begin
  process
  begin
    s <= '1' after 3 ns;
    wait for 3 ns;
    s <= '0';
    wait for 5 ns;
    wait;
  end process;
end behav;
