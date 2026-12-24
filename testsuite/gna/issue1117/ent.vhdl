library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity ent is
  generic (
    g : unsigned (31 downto 0);
    exp : natural;
    v : bit_vector := "1";
    vlen : natural := 1;
    b : bit_vector (3 downto 0) := "0001";
    bexp : natural := 1;
    n : std_logic_vector (0 to 7) := "00000000";
    nexp : string := "00000000");
end;

architecture a of ent is
begin
  process
    variable bval : natural;
  begin
    assert to_integer (g (30 downto 0)) = exp and g (31) = '1'
      severity failure;
    assert v'length = vlen severity failure;
    bval := 0;
    for i in b'range loop
      bval := bval * 2 + bit'pos (b (i));
    end loop;
    assert bval = bexp severity failure;
    for i in n'range loop
      assert std_logic'image (n (i))(2) = nexp (nexp'left + i)
        severity failure;
    end loop;
    wait;
  end process;
end;
