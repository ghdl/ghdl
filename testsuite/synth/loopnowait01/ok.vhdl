entity ok is
  port (o : out bit);
end;

architecture behav of ok is
  --  A long but finite loop of a constant function.
  function f return integer is
    variable n : integer := 0;
  begin
    while n < 100000 loop
      n := n + 1;
    end loop;
    return n;
  end;

  constant c : integer := f;
begin
  o <= '1' when c = 100000 else '0';
end;
