entity repro4 is
  port (clk : bit;
        v : bit;
        res : out bit_vector(1 downto 0));
end;

architecture behav of repro4 is
begin
  process (clk)
  begin
    if clk'event and clk = '1' then
      res(1) <= v;
    end if;
  end process;

  res (0) <= '0';
end behav;
