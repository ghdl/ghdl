architecture rtl of sub is
  signal s : bit;
begin
  s <= p;
end;

entity top is
end;
architecture a of top is
  signal x : bit;
  type rec is record a, b : bit; end record;
  signal r : rec;
  constant c : integer := 4;
begin
  g1 : for i in 0 to 1 generate
    signal y : bit;
  begin
    u : entity work.sub port map (x);
    y <= x;
  end generate;
  g2 : if true generate
    signal z : bit;
  begin
    b : block
      signal w : bit;
    begin
      w <= x;
    end block;
    z <= x;
  end generate;
  v : entity work.sub generic map (5) port map (x);
end;
