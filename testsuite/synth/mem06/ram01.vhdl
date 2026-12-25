library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity ram01 is
  port (clk, we : in std_logic;
        wa, ra : in std_logic_vector(1 downto 0);
        d : in std_logic_vector(7 downto 0);
        q : out std_logic_vector(7 downto 0));
end entity;

architecture rtl of ram01 is
  type mem_t is array (0 to 3) of std_logic_vector(7 downto 0);
  signal mem : mem_t := (others => x"00");
  --  Because of the initial value, the register is not merged with the read
  --  port: it is an asynchronous read followed by a register.
  signal r : std_logic_vector(7 downto 0) := x"00";
begin
  process (clk)
  begin
    if rising_edge(clk) then
      if we = '1' then
        mem(to_integer(unsigned(wa))) <= d;
      end if;
      --  Read-first: reads the old data when WA = RA.
      r <= mem(to_integer(unsigned(ra)));
    end if;
  end process;
  q <= r;
end architecture;
