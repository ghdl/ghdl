entity condwf01 is
  port (clk, a, b, c, d : bit; q, r, t, u : out bit);
end;
architecture behav of condwf01 is
begin
  process (clk) begin
    if clk'event and clk = '1' then
      q <= a when b = '1' else unaffected when c = '1' else d;
      r <= unaffected when b = '1' else a when c = '1' else unaffected when d = '1';
      u <= a; u <= unaffected when b = '1';
      t <= a when b = '1' else unaffected when c = '1';
    end if;
  end process;
end;
