--  Times of a waveform with different units.
entity wavetime01 is
end wavetime01;

architecture behav of wavetime01 is
  signal s : bit;
begin
  s <= '1' after 5 ns, '0' after 5500 ps, '1' after 9 ns;

  process
  begin
    wait for 5200 ps;
    assert s = '1' severity failure;
    wait for 1 ns;
    assert s = '0' severity failure;
    wait for 3 ns;
    assert s = '1' severity failure;
    wait;
  end process;
end behav;
