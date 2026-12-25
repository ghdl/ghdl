entity tb_condwf01 is end;
architecture behav of tb_condwf01 is
  signal clk, a, b, c, d, q, r, t, u : bit;
begin
  dut : entity work.condwf01 port map (clk, a, b, c, d, q, r, t, u);
  process
    variable eq, er, et : bit;
    variable v : natural;
  begin
    for i in 0 to 63 loop
      v := (i * 7 + i / 16) mod 16;
      a <= bit'val (v mod 2); b <= bit'val (v / 2 mod 2); c <= bit'val (v / 4 mod 2); d <= bit'val (v / 8);
      wait for 1 ns;
      if b = '1' then eq := a; elsif c = '0' then eq := d; end if;
      if b = '0' and c = '1' then er := a; end if;
      if b = '1' then et := a; end if;
      clk <= '1'; wait for 1 ns;
      if i > 20 then
        assert q = eq and r = er and t = et and u = a severity failure;
      end if;
      clk <= '0'; wait for 1 ns;
    end loop;
    wait;
  end process;
end;
