entity wavetime02 is
end wavetime02;

architecture behav of wavetime02 is
  signal s : bit;
begin
  s <= '1' after 5 ns, '0' after 5500 ps, '1' after 5400 ps;
end behav;
