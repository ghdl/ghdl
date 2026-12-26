entity ovflit01 is end;
architecture a of ovflit01 is
  type t is array (natural range <>) of bit_vector (7 downto 0);
  signal m : t (0 to 3); signal d : bit_vector (15 downto 0);
begin
  process variable k : natural := 1; begin
  m (k to k + 1) <= (d (15 downto 8), d (7 downto 1)); wait; end process;
end;
