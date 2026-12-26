entity ex is end ex;
architecture a of ex is
  function inc (a : integer) return integer is begin return a + 1; end inc;
  component other is
    generic (function g (a : integer) return integer);
    port (i : in integer; o : out integer);
  end component;
  for all : other use entity work.sub generic map (f => g) port map (i => i, o => o);
  signal i : integer := 4; signal o : integer;
begin
  u : other generic map (g => inc) port map (i => i, o => o);
  process begin wait for 1 ns; assert o = 5 severity failure; report "ex ok"; wait; end process;
end a;
