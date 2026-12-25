entity vcdrec01 is
end;
architecture a of vcdrec01 is
  type inner is record
    v : bit_vector (2 downto 0);
    b : boolean;
  end record;
  type rec is record
    a : bit;
    i : inner;
    u : bit_vector;
  end record;
  signal s : rec (u (0 to 3)) := ('1', ("010", true), "0110");
begin
  s.i.v <= "010", "101" after 1 ns;
  s.i.b <= true;
  s.a <= '1';
  s.u <= "0110", "1110" after 2 ns;
end;
