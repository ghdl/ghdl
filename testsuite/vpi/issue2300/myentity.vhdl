library ieee;
use ieee.std_logic_1164.all;

entity sub is
  port (a : in std_logic);
end sub;

architecture behav of sub is
begin
end behav;

library ieee;
use ieee.std_logic_1164.all;

entity myentity is
  generic (g_arr : string := "hello");
end myentity;

architecture arch of myentity is
  type mem_t is array (0 to 2) of std_logic_vector (7 downto 0);
  type int_arr is array (natural range <>) of integer;
  signal mem : mem_t := (x"10", x"20", x"30");
  constant mem_c : mem_t := (x"01", x"a5", x"03");
  constant int_c : int_arr (1 to 2) := (17, 34);
  constant vec_c : std_logic_vector (3 downto 0) := "1100";
  signal s : std_logic := '1';
begin
  inst : entity work.sub port map (s);

  process
  begin
    wait for 1 ns;
    assert mem_c (1) = x"a5" report "constant modified" severity failure;
    assert mem (1) = x"42" report "signal not modified" severity failure;
    wait;
  end process;
end arch;
