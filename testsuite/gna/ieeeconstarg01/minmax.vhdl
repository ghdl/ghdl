library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity static_minmax is
end;

architecture behav of static_minmax is
  constant s : signed (3 downto 0) := "1011";
begin
  process
    variable r : signed (3 downto 0) := "1011";
  begin
    case r is
      when minimum (s, 2) => report "min";
      when others => report "wrong" severity failure;
    end case;
    r := "1110";
    case r is
      when maximum (-2, s) => report "max";
      when others => report "wrong" severity failure;
    end case;
    assert minimum (-7, s) = "1001" and maximum (s, -7) = s;
    wait;
  end process;
end;
