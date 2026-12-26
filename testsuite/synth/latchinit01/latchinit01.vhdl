--  Initial values of latches.
library ieee;
use ieee.std_logic_1164.all;

entity latchinit01 is
  port (clk, en : in std_logic;
        d : in std_logic_vector (7 downto 0);
        q1 : out std_logic_vector (7 downto 0);
        q2 : out std_logic;
        q3 : out std_logic_vector (39 downto 0);
        q4 : out integer range -8 to 7 := -3);
end latchinit01;

architecture rtl of latchinit01 is
  signal s1 : std_logic_vector (7 downto 0) := x"5a";
  signal s2 : std_logic := '1';
  signal s3 : std_logic_vector (39 downto 0) := x"80_1234_5678";
begin
  process (en, d)
  begin
    if en = '1' then
      --  Only a part is a latch.
      s1 (5 downto 2) <= d (5 downto 2);
      s2 <= d (0);
      s3 (39 downto 8) <= d & d & d & d;
      q4 <= 5;
      if d (7) = '1' then
        q4 <= -8;
      end if;
    end if;
  end process;

  process (clk)
  begin
    if rising_edge (clk) then
      s1 (1 downto 0) <= d (1 downto 0);
      s1 (7 downto 6) <= d (7 downto 6);
      s3 (7 downto 0) <= d;
    end if;
  end process;

  q1 <= s1;
  q2 <= s2;
  q3 <= s3;
end rtl;
