entity gtyp01 is end;
architecture a of gtyp01 is
    package gk is generic (m : integer);
      type ph is range 0 to 1000 units u; k = 10 u; end units;
      type it is range 0 to 2;
      type ft is range 0.0 to 2.0;
    end;
    package ik is new gk generic map (m => 2);
begin
  process 
  begin
    assert ik.it'pos (ik.it'high) = 2 severity failure; assert ik.ph'image (ik.ph'high) = "1000 u" severity failure;
    report "ok"; wait;
  end process;
end;
