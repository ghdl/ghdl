entity tb_abort1 is
  generic (fail : boolean := false);
end;

architecture behav of tb_abort1 is
  signal clk, rst, x, y : bit;
begin
  dut : entity work.abort1
    port map (clk => clk, rst => rst, x => x, y => y);

  process
    procedure pulse is
    begin
      wait for 1 ns;
      clk <= '1';
      wait for 1 ns;
      clk <= '0';
    end pulse;
  begin
    --  The properties are aborted.
    rst <= '1';
    pulse;
    x <= '1';
    pulse;
    --  They hold.
    y <= '1';
    rst <= '0';
    pulse;
    --  They fail.
    if fail then
      y <= '0';
      pulse;
    end if;
    wait;
  end process;
end;
