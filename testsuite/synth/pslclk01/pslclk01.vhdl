entity pslclk01 is port (clk, clk2, b, c1, c2 : bit); end;
architecture behav of pslclk01 is
  signal en : bit := '0';
  signal cnt : natural range 0 to 7 := 0;
begin
  process (clk) begin
    if clk'event and clk = '1' then
      if cnt = 7 then en <= '1'; else cnt <= cnt + 1; end if;
    end if;
  end process;
  a1 : assert always (en = '1' -> prev (b, 1, rising_edge (clk2)) = c1) @(clk'event and clk = '1');
  a2 : assert always (en = '1' -> prev (b, 2, clk2'event and clk2 = '1') = c2) @(clk'event and clk = '1');
  a3 : assert always ((en = '1' and b = '1' and c1 = '0') -> rose (b, rising_edge (clk2))) @(clk'event and clk = '1');
  a4 : assert always ((en = '1' and b = '0' and c1 = '1') -> fell (b, rising_edge (clk2))) @(clk'event and clk = '1');
  a5 : assert always ((en = '1' and b = c1) -> stable (b, rising_edge (clk2))) @(clk'event and clk = '1');
end;
