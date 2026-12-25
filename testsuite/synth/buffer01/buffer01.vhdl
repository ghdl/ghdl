entity buffer01 is
  port (a : in integer range 0 to 7;
        b : buffer integer range 0 to 7;
        c : buffer bit_vector (1 downto 0));
end;

architecture behav of buffer01 is
begin
  b <= a;
  c <= "10" when b = 3 else "01";
end;
