entity openout01_sub is port (i : bit_vector (3 downto 0); o : out bit_vector (3 downto 0)); end;
architecture behav of openout01_sub is begin o <= not i; end;
entity openout01 is port (i : bit_vector (3 downto 0); o : out bit_vector (1 downto 0); p : out bit); end;
architecture behav of openout01 is
  component openout01_sub is port (i : bit_vector (3 downto 0); o : out bit_vector (3 downto 0)); end component;
begin
  c1 : openout01_sub port map (i => i, o (1 downto 0) => o, o (3 downto 2) => open);
  c2 : openout01_sub port map (i => i, o (0) => open, o (1) => p, o (2) => open, o (3) => open);
end;
