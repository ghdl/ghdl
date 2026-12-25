entity strix02 is generic (g : integer := 3); end;
architecture b of strix02 is
  subtype s is integer range g to 20;
  type my_bv is array (s range <>) of bit;
  type iv is array (s range <>) of integer;
  constant e : my_bv := "101";
  constant e2 : iv := (4, 5, 6);
  function f (x : my_bv) return natural is begin return x'length * 100 + x'left * 10 + x'right; end;
  function f (x : iv) return natural is begin return x'length * 100 + x'left * 10 + x'right; end;
begin
  process begin
    report integer'image (f (e)) & " " & integer'image (f (e2)) & " " & integer'image (f (iv'(7, 8))) & " " & integer'image (f (e & '1')) & " " & integer'image (f (e2 & 1 & 2));
    wait;
  end process;
end;
