--  Port without range, associated with a type conversion or with a qualified
--  expression that reads a signal.
library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity inertial02_sub is
  port (level : in unsigned;
        o : out natural range 0 to 1023);
end inertial02_sub;

architecture rtl of inertial02_sub is
begin
  o <= to_integer (level) + 100 * level'length;
end rtl;

library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity inertial02 is
  generic (w : natural := 5);
  port (n : in natural range 0 to 63;
        s : in unsigned (3 downto 0);
        v : in std_logic_vector (3 downto 0);
        o1, o2, o3, o4, o5, o6 : out natural range 0 to 1023);
end inertial02;

architecture rtl of inertial02 is
  subtype level_t is unsigned (3 downto 0);
  subtype wide_t is unsigned (w - 1 downto 0);
begin
  u1 : entity work.inertial02_sub
    port map (level => level_t (to_unsigned (n / 4, 4)), o => o1);
  u2 : entity work.inertial02_sub
    port map (level => level_t'(to_unsigned (n / 4, 4)), o => o2);
  u3 : entity work.inertial02_sub
    port map (level => wide_t (to_unsigned (n / 4, w)), o => o3);
  u4 : entity work.inertial02_sub
    port map (level => level_t (s), o => o4);
  u5 : entity work.inertial02_sub
    port map (level => level_t'(s), o => o5);
  u6 : entity work.inertial02_sub
    port map (level => level_t (v and std_logic_vector (s)), o => o6);
end rtl;
