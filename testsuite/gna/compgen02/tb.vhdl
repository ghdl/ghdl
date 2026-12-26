entity lf is
  port (i : in integer; o : out integer);
end lf;
architecture a of lf is
begin
  o <= i + 1;
end a;
entity md is
  generic (type t);
  port (i : in integer; o : out integer);
end md;
architecture a of md is
  component lf is
    port (i : in integer; o : out integer);
  end component;
begin
  u : lf port map (i => i, o => o);
end a;
entity tb is end tb;
architecture a of tb is
  signal i : integer := 4; signal o : integer;
begin
  u : entity work.md generic map (t => bit) port map (i => i, o => o);
  process begin wait for 1 ns; assert o = 5 severity failure; report "ok"; wait; end process;
end a;
