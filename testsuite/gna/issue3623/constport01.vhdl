--  A constant associated with a port whose type is declared in an interface
--  package.
package shape is
  generic (last : positive := 10);
  subtype index is natural range 0 to last;
  type point is record x : index; tag : bit_vector (1 to 3); end record;
  subtype spot is point;
  type pair is record first : point; count : natural; end record;
end package;

entity sink is
  generic (package s is new work.shape generic map (<>));
  port (a : in s.point; b : in s.pair; c : in s.spot);
end;

architecture behav of sink is
begin
  process
  begin
    wait for 1 ns;
    assert a.x = 7 and a.tag = "101" severity failure;
    assert b.first.x = 7 and b.first.tag = "101" and b.count = 5
      severity failure;
    assert c.x = 7 severity failure;
    wait;
  end process;
end;

entity constport01 is
end;

architecture behav of constport01 is
  package s20 is new work.shape generic map (last => 20);
  constant p : s20.point := (x => 7, tag => "101");
  constant q : s20.pair := (first => p, count => 5);
begin
  dut : entity work.sink generic map (s => s20) port map (a => p, b => q, c => p);
end;
