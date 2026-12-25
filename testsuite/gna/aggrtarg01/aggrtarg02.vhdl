--  The bounds and the ranges of the elements of the target must be checked.
library ieee;
use ieee.std_logic_1164.all;

entity aggrtarg02 is
  generic (n : natural := 3;
           test : natural := 0);
end;

architecture behav of aggrtarg02 is
  type rec is record
    a : std_logic_vector (3 downto 0);
    i : integer;
  end record;
  type arr is array (0 to 1) of std_logic_vector (3 downto 0);

  signal sa : std_logic_vector (n - 1 downto 0);
  signal si : integer;
begin
  process
    variable a, b : std_logic_vector (n - 1 downto 0);
    variable i : integer;
    variable j : natural range 0 to n;
    variable k : std_logic_vector (3 downto 0);
    variable v : rec := ("1111", 77);
    variable w : arr := ("1100", "0011");
    variable x : std_logic_vector (n + 3 downto 0) := (others => '1');
    variable y : std_logic_vector (n + 4 downto 0) := (others => '1');
    variable z : std_logic_vector (n + 2 downto 0) := (others => '1');
  begin
    case test is
      when 0 => (k, i) := v;
      when 1 => (a, i) := v;
      when 2 => (k, j) := v;
      when 3 => (a, b) := w;
      when 4 => (sa, si) <= v;
      when 5 => (k, a) := x;
        assert k = "1111" and a = (a'range => '1') severity failure;
      when 6 => (k, a) := y;
      when others => (k, a) := z;
    end case;
    wait;
  end process;
end;
