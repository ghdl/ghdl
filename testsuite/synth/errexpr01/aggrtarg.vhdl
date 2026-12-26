entity aggrtarg is
  port (a : in bit_vector (3 downto 0);
        o : out bit);
end aggrtarg;

architecture rtl of aggrtarg is
begin
  process (all)
    variable v : bit_vector (3 downto 0);
  begin
    (v (3), v (2), v (4), v (0)) := a;
    o <= v (0);
  end process;
end rtl;
