entity tb_abort2 is
  generic (fail : boolean := false);
end;

architecture behav of tb_abort2 is
  signal clk, en, rst, x, y : bit;
begin
  dut : entity work.abort2
    port map (clk => clk, en => en, rst => rst, x => x, y => y);

  process
    procedure pulse is
    begin
      wait for 1 ns;
      clk <= '1';
      wait for 1 ns;
      clk <= '0';
    end pulse;
  begin
    --  Aborted, clock enabled.
    en <= '1';
    rst <= '1';
    pulse;
    x <= '1';
    pulse;
    --  Aborted, clock not enabled.
    en <= '0';
    pulse;
    --  Not aborted, but the clock is not enabled.
    rst <= '0';
    pulse;
    --  They hold; p_next is waiting for y.
    en <= '1';
    y <= '1';
    pulse;
    --  The abort is active only while the clock is not enabled: p_next
    --  doesn't wait anymore for y.
    en <= '0';
    y <= '0';
    rst <= '1';
    pulse;
    rst <= '0';
    x <= '0';
    pulse;
    en <= '1';
    pulse;
    --  They fail.
    if fail then
      x <= '1';
      pulse;
    end if;
    wait;
  end process;
end;
