--  A constant memory read only with constant addresses.
entity rom03 is
  port (i : in natural range 0 to 3;
        o : out bit_vector (7 downto 0));
end rom03;

architecture behav of rom03 is
  type mem_t is array (0 to 3) of bit_vector (7 downto 0);
begin
  process (i)
    variable m : mem_t;
    variable k : natural range 0 to 3;
  begin
    m := (x"12", x"34", x"56", x"78");
    k := 2;
    k := k;
    m (i) := not m (k);
    o <= m (3);
  end process;
end behav;
