library ieee;
use ieee.std_logic_1164.all;

--  The names of these ports are also used by the signals of the wrapper.
entity wrapname01 is
  port (wrap : in std_logic_vector (3 downto 0);
        wrap_o : in std_logic_vector (3 downto 0);
        typ_wrap_o2 : in std_logic_vector (3 downto 0);
        o : out std_logic_vector (3 downto 0);
        o2 : out std_logic_vector (3 downto 0));
end wrapname01;

architecture behav of wrapname01 is
begin
  o <= wrap_o and wrap;
  o2 <= typ_wrap_o2 xor wrap;
end behav;
