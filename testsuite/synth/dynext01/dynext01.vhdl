library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity dynext01 is
  port (i : in std_logic_vector (2 downto 0);
        a, b : in std_logic_vector (2 downto 0);
        o, p : out std_logic_vector (2 downto 0));
end;

--  Dynamic slices which have only one possible position, on a part of a
--  wider net.
architecture behav of dynext01 is
  type rec is record
    f, g : std_logic_vector (2 downto 0);
  end record;
  signal r : rec;
begin
  r <= (a, b);
  o <= r.f ((0 + (to_integer (unsigned (i)) mod 1) + 2)
            downto (0 + (to_integer (unsigned (i)) mod 1)));
  p <= r.g ((0 + (to_integer (unsigned (i)) mod 1) + 2)
            downto (0 + (to_integer (unsigned (i)) mod 1)));
end;
