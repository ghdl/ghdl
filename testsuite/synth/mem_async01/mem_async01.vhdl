library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

--  The asynchronous reads see the value just written.
entity mem_async01 is
  port (clk, we : in std_logic;
        a, b : in unsigned (1 downto 0);
        d : in std_logic_vector (7 downto 0);
        qa, qb : out std_logic_vector (7 downto 0));
end mem_async01;

architecture behav of mem_async01 is
  type ram_t is array (0 to 3) of std_logic_vector (7 downto 0);
  signal ram : ram_t := (x"10", x"21", x"32", x"43");
begin
  process (clk)
  begin
    if rising_edge (clk) then
      if we = '1' then
        ram (to_integer (a)) <= d;
      end if;
    end if;
  end process;
  qa <= ram (to_integer (a));
  qb <= ram (to_integer (b));
end behav;
