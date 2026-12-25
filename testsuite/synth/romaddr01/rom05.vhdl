library ieee;
use ieee.std_logic_1164.all;

--  Memories whose address cannot reach the last word.
entity rom05 is
  port (clk : in std_logic;
        we : in std_logic;
        a : in natural range 0 to 3;
        d : in std_logic_vector (7 downto 0);
        q, r : out std_logic_vector (7 downto 0);
        s : out std_logic_vector (0 downto 0));
end rom05;

architecture behav of rom05 is
  type mem_t is array (natural range <>) of std_logic_vector (7 downto 0);
  constant rom : mem_t (0 to 5) :=
    (x"12", x"9a", x"c4", x"3f", x"77", x"e1");
  constant bits : std_logic_vector (5 downto 0) := "010110";
  signal ram : mem_t (0 to 8) := (others => x"00");
begin
  q <= rom (a);
  s <= bits (a downto a);

  process (clk)
  begin
    if rising_edge (clk) then
      if we = '1' then
        ram (a) <= d;
      end if;
    end if;
  end process;
  r <= ram (a);
end behav;
