--  Clocks of type boolean and bit.
entity booledge01 is
  port (clk : in boolean; bclk : in bit; d : in bit; q, qn, qb : out bit);
end;

architecture behav of booledge01 is
begin
  process (clk)
  begin
    if rising_edge (clk) then
      q <= d;
    end if;
  end process;

  process (clk)
  begin
    if falling_edge (clk) then
      qn <= d;
    end if;
  end process;

  qb <= d when rising_edge (bclk);
end;
