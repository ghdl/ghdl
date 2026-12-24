entity div is end;
architecture a of div is
  signal clk : bit;
begin
  clk <= not clk after 10 ns;
  process (clk)
    variable i : natural := 0; variable r : integer;
  begin
    if clk'event and clk = '1' then
      r := 10 / i;
    end if;
  end process;
end;
