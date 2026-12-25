--  A variable or signal which is only assigned to itself keeps its initial
--  value.
entity init01 is
  port (clk, c : in bit;
        o, p, q : out bit_vector (3 downto 0));
end init01;

architecture behav of init01 is
  signal s : bit_vector (3 downto 0) := "1010";
begin
  process (clk)
    variable k : bit_vector (3 downto 0) := "0110";
    variable l : bit_vector (3 downto 0) := "1001";
  begin
    if clk'event and clk = '1' then
      k := k;
      if c = '1' then
        l (3 downto 1) := l (3 downto 1);
      end if;
      l (0) := c;
      o <= k;
      p <= l;
    end if;
  end process;

  s <= s;
  q <= s;
end behav;
