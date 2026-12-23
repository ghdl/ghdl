library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity rot is
  port (n : in unsigned(3 downto 0);
        i5 : in natural range 0 to 5;
        a8 : in unsigned(7 downto 0);
        l8, r8 : out unsigned(7 downto 0);
        l8_9, r8_9 : out unsigned(7 downto 0);
        a6 : in unsigned(5 downto 0);
        l6, r6 : out unsigned(5 downto 0);
        l6_i5, r6_i5 : out unsigned(5 downto 0);
        l6_7, r6_7 : out unsigned(5 downto 0);
        a5 : in unsigned(4 downto 0);
        l5, r5 : out unsigned(4 downto 0);
        a1 : in unsigned(0 downto 0);
        l1, r1 : out unsigned(0 downto 0));
end rot;

architecture behav of rot is
begin
  --  Length is a power of 2.
  l8 <= rotate_left (a8, to_integer (n));
  r8 <= rotate_right (a8, to_integer (n));

  --  Constant count.
  l8_9 <= rotate_left (a8, 9);
  r8_9 <= rotate_right (a8, 9);

  --  Length is not a power of 2.
  l6 <= rotate_left (a6, to_integer (n));
  r6 <= rotate_right (a6, to_integer (n));
  l6_i5 <= rotate_left (a6, i5);
  r6_i5 <= rotate_right (a6, i5);
  l6_7 <= rotate_left (a6, 7);
  r6_7 <= rotate_right (a6, 7);
  l5 <= rotate_left (a5, to_integer (n));
  r5 <= rotate_right (a5, to_integer (n));

  l1 <= rotate_left (a1, to_integer (n));
  r1 <= rotate_right (a1, to_integer (n));
end behav;
