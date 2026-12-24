entity def3_e is generic (procedure q (n : integer) is <>); end;
architecture a of def3_e is begin process begin q (4); wait; end process; end;
entity def3 is end;
architecture a of def3 is
  procedure q (n : integer) is begin report "n " & integer'image (n); end;
begin
  i1 : entity work.def3_e generic map (open);
  i2 : entity work.def3_e;
end;
