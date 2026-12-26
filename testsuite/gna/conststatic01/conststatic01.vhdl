--  Constants without an explicit index range are locally static, whatever the
--  locally static expression of the initial value is.
library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

package conststatic01_pkg is
  constant w : positive := 4;
  constant c1 : std_logic_vector := std_logic_vector (to_unsigned (1, w));
  constant c2 : std_logic_vector (w - 1 downto 0) :=
    std_logic_vector (to_unsigned (2, w));
  constant c3 : std_logic_vector := c1 or c2;
  constant c4 : unsigned := unsigned (c1) + 3;
  constant c5 : std_logic_vector := std_logic_vector (c4 + 1);
  constant c6 : std_logic_vector := not std_logic_vector'(w - 1 downto 0 => c1 (3));
  constant c7 : bit_vector := x"5" xor x"2";
  constant c8 : std_logic_vector := to_stdlogicvector (c7) and x"8";
end conststatic01_pkg;

library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;
use work.conststatic01_pkg.all;

entity conststatic01 is
end conststatic01;

architecture behav of conststatic01 is
  signal s : std_logic_vector (3 downto 0);

  function decode (v : std_logic_vector (3 downto 0)) return natural is
  begin
    case v is
      when c1 => return 1;
      when c2 => return 2;
      when c3 => return 3;
      when c5 => return 5;
      when others => return 0;
    end case;
  end decode;

  function decode_u (v : unsigned (3 downto 0)) return natural is
  begin
    case v is
      when c4 => return 4;
      when others => return 0;
    end case;
  end decode_u;

  function decode_b (v : bit_vector (3 downto 0)) return natural is
  begin
    case v is
      when c7 => return 7;
      when others => return 0;
    end case;
  end decode_b;
begin
  process
    variable exp : natural;
  begin
    for i in 0 to 15 loop
      s <= std_logic_vector (to_unsigned (i, 4));
      wait for 1 ns;
      exp := i;
      if i = 4 or i > 5 then
        exp := 0;
      end if;
      assert decode (s) = exp severity failure;
      assert (decode_u (unsigned (s)) = 4) = (i = 4) severity failure;
      assert (decode_b (to_bitvector (s)) = 7) = (i = 7) severity failure;
    end loop;

    --  The index range is the one of the value.
    assert c1'left = 3 and c1'right = 0 severity failure;
    assert c4'left = 3 and c4'right = 0 severity failure;
    assert c5'length = 4 and c6 = "1111" and c8 = "0000" severity failure;
    report "end of test";
    wait;
  end process;
end behav;
