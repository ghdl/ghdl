entity slicedir01 is generic (n : natural := 0); end;
architecture a of slicedir01 is
  procedure p (len : natural) is
    variable res : bit_vector (7 downto 0);
  begin
    res (len to n + 7) := (len to n + 7 => '1');
    report "failure expected";
  end;
begin
  process begin p (7); wait; end process;
end;
