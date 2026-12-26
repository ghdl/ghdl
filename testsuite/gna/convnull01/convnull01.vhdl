--  Conversion function in a port map, for a null formal.
entity convnull01_sub is
  generic (w : natural);
  port (o : out bit_vector (w - 1 downto 0));
end convnull01_sub;

architecture behav of convnull01_sub is
begin
  o <= (others => '1');
end behav;

entity convnull01 is
end convnull01;

architecture behav of convnull01 is
  --  Append a '1' to V.
  function append (v : bit_vector) return bit_vector is
  begin
    return v & '1';
  end append;

  signal s0 : bit_vector (0 downto 0);
  signal s1 : bit_vector (1 downto 0);
begin
  inst0 : entity work.convnull01_sub
    generic map (w => 0)
    port map (append (o) => s0);

  inst1 : entity work.convnull01_sub
    generic map (w => 1)
    port map (append (o) => s1);

  process
  begin
    wait for 1 ns;
    assert s0 = "1" severity failure;
    assert s1 = "11" severity failure;
    wait;
  end process;
end behav;
