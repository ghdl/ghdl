library ieee; use ieee.std_logic_1164.all;
entity sub is port (clk : in std_logic; n : in natural range 0 to 7; o : out std_logic); end;
architecture a of sub is signal s : std_logic; begin
  s <= '1' when n = 2 else '0'; o <= s;
end;
library ieee; use ieee.std_logic_1164.all;
entity top is port (clk : in std_logic; q : out std_logic); end;
architecture a of top is signal n : natural range 0 to 7 := 0; begin
  process (clk) begin if rising_edge (clk) then n <= (n + 1) mod 8; end if; end process;
  i1 : entity work.sub port map (clk, n, q);
  i2 : entity work.sub port map (clk, n, open);
end;
