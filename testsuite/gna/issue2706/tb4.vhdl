entity tb4 is
end tb4;

architecture behav of tb4 is
  signal s : bit;
begin
  process
  begin
    s <= '1';
    wait for 7 ns;
    s <= '0';
    --  No change at the end.
    wait for 1 ns;
    wait;
  end process;
end behav;
