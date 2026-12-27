library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity sdiv is
  port (a : std_logic_vector (2 downto 0);
        b : std_logic_vector (4 downto 0);
        o0, o1, o2, o3, o4, o5, o6 : out std_logic_vector (2 downto 0));
end;

architecture behav of sdiv is
  signal i : integer range -16 to 15;
begin
  i <= to_integer (signed (b));

  process (a, b, i)
    variable v, d : signed (2 downto 0);
    variable j : integer range -16 to 15;
  begin
    v := signed (a);
    --  Divisors which are never zero.
    j := i;
    if i = 0 then
      j := 1;
    end if;
    d := v;
    if a = "000" then
      d := "001";
    end if;

    --  An integer which doesn't fit in the length of the vector.
    o0 <= std_logic_vector (v / 4);
    o1 <= std_logic_vector (v mod 9);
    --  Non-constant integer.
    o2 <= std_logic_vector (v / j);
    o3 <= std_logic_vector (v mod j);
    --  Integer divided by vector.
    o4 <= std_logic_vector (100 / d);
    o5 <= std_logic_vector ((-8) / d);
    o6 <= std_logic_vector (j / d);
  end process;
end;
