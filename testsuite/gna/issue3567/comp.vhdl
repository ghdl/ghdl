entity sub is
  generic (function f (a : integer) return integer);
  port (o : out integer);
end;

architecture a of sub is
begin
  o <= f (3);
end;

entity comp is
end;

architecture a of comp is
  component sub is
    generic (function f (a : integer) return integer);
    port (o : out integer);
  end component;

  function g (a : integer) return integer is
  begin
    return a + 1;
  end;

  signal o : integer;
begin
  u : sub generic map (f => g) port map (o);
end;
