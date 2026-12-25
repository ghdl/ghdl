--  The initial value of the drivers of a port is its default value, however
--  the port is associated.
entity portdef01_sub is
  generic (w : natural := 4);
  port (a : out integer := 7;
        b : inout bit_vector (w - 1 downto 0) := (0 => '1', others => '0');
        c : out bit_vector := "101";
        d : out real := 2.5;
        e : out bit_vector (1 downto 0) := "10");
end;
architecture behav of portdef01_sub is
begin
  process
  begin
    assert a'driving_value = 7 severity failure;
    assert b'driving_value = "0001" severity failure;
    assert c'driving_value = "101" severity failure;
    assert d'driving_value = 2.5 severity failure;
    assert e'driving_value = "10" severity failure;
    wait for 1 ns;
    a <= 8;
    b <= not b;
    c <= "010";
    d <= 3.5;
    e <= "01";
    wait;
  end process;
end;

entity portdef01 is
end;
architecture behav of portdef01 is
  signal a1 : integer;
  signal b1 : bit_vector (3 downto 0);
  signal c1, c2 : bit_vector (0 to 2);
  signal d1 : integer;
  signal e1, e2 : bit;
begin
  opened : entity work.portdef01_sub
    port map (a => open, b => open, c => c2, d => open, e => open);
  assoc : entity work.portdef01_sub
    port map (a => a1, b => b1, c => c1, integer (d) => d1,
              e (0) => e1, e (1) => e2);
  process
  begin
    wait for 0 ns;
    assert a1 = 7 and b1 = "0001" and c1 = "101" and c2 = "101" severity failure;
    assert d1 = integer (2.5) and e1 = '0' and e2 = '1' severity failure;
    wait for 2 ns;
    assert a1 = 8 and b1 = "1110" and c1 = "010" severity failure;
    assert d1 = integer (3.5) and e1 = '1' and e2 = '0' severity failure;
    report "ok";
    wait;
  end process;
end;
