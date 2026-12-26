entity strix01 is generic (g : natural := 7); end;
architecture b of strix01 is
  subtype s is integer range 0 to g;
  type my_bv is array (s range <>) of bit;
  constant c : my_bv := "0110";
  signal d : my_bv (0 to 3) := "0110";
  constant e : my_bv := ('1', '0', '1');
  function f (x : my_bv) return natural is begin return x'length * 10 + x'left; end;
begin
  process begin
    report integer'image (c'length) & integer'image (f ("011")) & integer'image (f (d & '1')) & integer'image (f (e & "11"));
    assert d = "0110" severity failure;
    wait;
  end process;
end;
