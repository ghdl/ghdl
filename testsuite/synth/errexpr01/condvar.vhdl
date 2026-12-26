entity condvar is
  generic (h : integer := 9);
  port (a : in bit_vector (3 downto 0);
        o : out bit);
end condvar;

architecture rtl of condvar is
begin
  process (all)
    variable v : bit;
  begin
    v := '0' when a (h) = '1' else '1';
    o <= v;
  end process;
end rtl;
