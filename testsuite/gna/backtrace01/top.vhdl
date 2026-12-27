use work.p.all;
entity top is end;
architecture a of top is
  signal s : integer := 0;
begin
  process
    variable v : integer;
  begin
    v := f (10, s);
    report integer'image (v);
    wait;
  end process;
end;
