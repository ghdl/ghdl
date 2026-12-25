entity conv_out01 is end;
architecture a of conv_out01 is
  type rec is record a, b : integer; end record;
  subtype bv4 is bit_vector (3 downto 0);
  function to_i (v : bv4) return integer is variable r : integer := 0; begin
    for i in v'range loop r := r * 2; if v (i) = '1' then r := r + 1; end if; end loop; return r; end;
  function to_b (i : integer) return bv4 is variable r : bv4; variable n : integer := i; begin
    for k in 0 to 3 loop if n mod 2 = 1 then r (k) := '1'; end if; n := n / 2; end loop; return r; end;
  function inv (v : bv4) return bv4 is begin return not v; end;
  function idt (v : bv4) return bv4 is begin return v; end;
  function r2i (v : rec) return integer is begin return v.a * 100 + v.b; end;
  function i2r (v : integer) return rec is begin return (v / 100, v mod 100); end;
  function swap (v : rec) return rec is begin return (v.b, v.a); end;
  procedure o1 (x : out bv4) is begin x (2) := '1'; end;
  procedure io1 (x : inout bv4) is begin x (0) := '1'; end;
  procedure io2 (x : inout bit_vector) is begin assert x'length = 4; x (x'left) := '1'; end;
  procedure ou2 (x : out bit_vector) is begin assert x'length = 4 severity failure; x (x'left) := '1'; end;
  procedure o3 (x : out rec) is begin x.b := 5; x.a := 7; end;
  procedure io3 (x : inout rec; k : integer) is begin x.b := x.b + k; end;
  procedure w1 (x : out bv4; y : inout bv4; z : inout bit_vector; r : inout rec; q : out bit_vector) is
  begin x (1) := '1'; wait for 1 ns; y (3) := not y (3); wait for 1 ns; z (z'right) := '1'; r.a := r.a + 1; q (q'right) := '1'; wait for 1 ns; end;
begin
  process
    variable i, j, k, l, m : integer; variable v : bv4; variable r : rec;
  begin
    o1 (to_i (x) => i); assert i = 4 severity failure;
    o1 (inv (x) => v); assert v = "1011" severity failure;
    i := 6; io1 (to_i (x) => to_b (i)); assert i = 7 severity failure;
    v := "0100"; io1 (inv (x) => inv (v)); assert v = "0100" severity failure;
    v := "0101"; io1 (inv (x) => idt (v)); assert v = "1010" severity failure;
    v := "0100"; io1 (idt (x) => inv (v)); assert v = "1011" severity failure;
    i := 2; io2 (to_i (x) => to_b (i)); assert i = 10 severity failure;
    ou2 (to_i (x) => i); assert i = 8 severity failure;
    ou2 (inv (x) => v); assert v = "0111" severity failure;
    o3 (r2i (x) => i); assert i = 705 severity failure;
    o3 (swap (x) => r); assert r = (5, 7) severity failure;
    i := 304; io3 (r2i (x) => i2r (i), k => 9); assert i = 313 severity failure;
    r := (1, 2); io3 (swap (x) => swap (r), k => 9); assert r = (10, 2) severity failure;
    j := 3; k := 6; l := 203;
    w1 (to_i (x) => i, to_i (y) => to_b (j), to_i (z) => to_b (k), r2i (r) => i2r (l), to_i (q) => m);
    assert i = 2 and j = 11 and k = 7 and l = 303 and m = 1 severity failure;
    report "ok";
    wait;
  end process;
end;
