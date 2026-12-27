--  Predefined ieee functions which are evaluated or synthesized natively.
library ieee;
use ieee.std_logic_1164.all;
use ieee.std_logic_arith.all;

entity arith is
  port (
    a : in unsigned (3 downto 0);
    s : in signed (3 downto 0);
    l : in std_ulogic;
    i : in integer range -8 to 7;
    o0 : out unsigned (5 downto 0);
    o1 : out unsigned (5 downto 0);
    o2 : out signed (5 downto 0);
    o3 : out signed (5 downto 0);
    o4 : out unsigned (2 downto 0);
    o5 : out signed (2 downto 0);
    o6 : out std_logic_vector (2 downto 0);
    o7 : out integer;
    o8 : out integer;
    o9 : out unsigned (5 downto 0);
    o10 : out unsigned (5 downto 0);
    o11 : out signed (5 downto 0);
    o12 : out signed (5 downto 0);
    o13 : out unsigned (2 downto 0);
    o14 : out signed (2 downto 0);
    o15 : out std_logic_vector (2 downto 0);
    o16 : out integer;
    o17 : out integer);
end arith;

architecture behav of arith is
  constant ca : unsigned (3 downto 0) := "1010";
  constant cs : signed (3 downto 0) := "1101";
  constant cl : std_ulogic := '1';
  constant ci : integer range -8 to 7 := -3;
begin
  o0 <= conv_unsigned (a, 6);
  o1 <= conv_unsigned (s, 6);
  o2 <= conv_signed (a, 6);
  o3 <= conv_signed (s, 6);
  o4 <= conv_unsigned (l, 3);
  o5 <= conv_signed (l, 3);
  o6 <= conv_std_logic_vector (l, 3);
  o7 <= conv_integer (s);
  o8 <= conv_integer (i);
  o9 <= conv_unsigned (ca, 6);
  o10 <= conv_unsigned (cs, 6);
  o11 <= conv_signed (ca, 6);
  o12 <= conv_signed (cs, 6);
  o13 <= conv_unsigned (cl, 3);
  o14 <= conv_signed (cl, 3);
  o15 <= conv_std_logic_vector (cl, 3);
  o16 <= conv_integer (cs);
  o17 <= conv_integer (ci);
end behav;
