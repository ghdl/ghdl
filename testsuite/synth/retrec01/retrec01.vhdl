library ieee;
use ieee.std_logic_1164.all;

entity retrec01 is
  port (x : in std_logic_vector (4 downto 0);
        ones : out natural range 0 to 5;
        any : out std_logic;
        first : out natural range 0 to 5);
end;

architecture behav of retrec01 is
  --  Every path of the first 'if' returns, but only after a condition
  --  which is not static: the recursive calls must not be expanded there.
  function count (v : std_logic_vector) return natural is
    alias a : std_logic_vector (0 to v'length - 1) is v;
  begin
    if a'length = 1 then
      if a (0) = '1' then
        return 1;
      end if;
      return 0;
    end if;
    return count (a (0 to a'length / 2 - 1))
      + count (a (a'length / 2 to a'length - 1));
  end;

  function reduce (v : std_logic_vector) return std_logic is
    alias a : std_logic_vector (0 to v'length - 1) is v;
  begin
    if a'length > 0 then
      for i in a'range loop
        if a (i) = '1' then
          return '1';
        end if;
        return reduce (a (i + 1 to a'right));
      end loop;
    end if;
    return '0';
  end;

  procedure search (v : std_logic_vector; res : inout natural) is
    alias a : std_logic_vector (0 to v'length - 1) is v;
  begin
    if a'length /= 0 then
      if a (0) = '1' then
        return;
      end if;
      res := res + 1;
      search (a (1 to a'right), res);
    end if;
  end;
begin
  ones <= count (x);
  any <= reduce (x);

  process (x)
    variable res : natural range 0 to 5;
  begin
    res := 0;
    search (x, res);
    first <= res;
  end process;
end;
