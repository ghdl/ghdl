entity delayed02_sub is port (p : in bit; q, r : out bit); end;
architecture a of delayed02_sub is
begin
  q <= p'delayed (1 ns);
  r <= '1' when p'stable (1 ns) else '0';
end;
entity delayed02 is end;
architecture a of delayed02 is
  signal s, t, g : bit;
  signal d1, d2, d3, q, r, r3, st2 : bit;
  signal st, l1, l2 : boolean;
begin
  --  Pulses as wide as the delays.
  process begin
    s <= transport '1' after 1 ns, '0' after 2 ns, '1' after 5 ns, '0' after 6 ns, '1' after 7 ns, '0' after 9 ns;
    t <= transport '1' after 3 ns, '0' after 5 ns, '1' after 6 ns;
    wait;
  end process;
  d1 <= transport s after 1 ns;
  d2 <= transport s after 2 ns;
  d3 <= transport s after 3 ns;
  dut : entity work.delayed02_sub port map (p => s'delayed (1 ns), q => q, r => r);
  b : block (s'stable (1 ns) and t = '1')
  begin
    g <= '1' when guard else '0';
    l1 <= guard;
  end block;
  process begin
    wait for 1 ns;
    for i in 1 to 15 loop
      wait for 500 ps;
      assert s'delayed (1 ns) = d1 severity failure;
      assert s'delayed (1 ns)'delayed (1 ns) = d2 severity failure;
      assert s'delayed (1 ns)'delayed (2 ns) = d3 severity failure;
      assert q = d2 severity failure;
      assert s'stable (1 ns) = (s'last_event >= 1 ns) severity failure;
      assert s'delayed (1 ns)'stable (1 ns) = (d1'last_event >= 1 ns) severity failure;
      assert (r = '1') = (d1'last_event >= 1 ns) severity failure;
      assert l1 = (s'last_event >= 1 ns and t = '1') severity failure;
      wait for 500 ps;
    end loop;
    report "done";
    wait;
  end process;
end;
