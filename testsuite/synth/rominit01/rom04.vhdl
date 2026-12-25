--  A constant which is also the initial value of a modified variable.
entity rom04 is
  port (c : in bit;
        i, j : in natural range 0 to 7;
        o : out bit_vector (7 downto 0));
end rom04;

architecture behav of rom04 is
begin
  process (c, i, j)
    variable va : bit_vector (7 downto 0) := x"59";
    variable v : bit_vector (7 downto 0);
  begin
    v := x"00";
    if c = '1' then
      v := va;
      v (i) := v (j);
    end if;
    o <= v;
  end process;
end behav;
