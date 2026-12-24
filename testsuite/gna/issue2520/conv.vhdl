entity conv is end;
architecture behav of conv is
  type real2 is array (natural range <>, natural range <>) of real;
  type int2 is array (natural range <>, natural range <>) of integer;
  type rvv is array (natural range <>) of real_vector (1 to 2);
  type ivv is array (natural range <>) of integer_vector (1 to 2);
  subtype r3 is real_vector (3 downto 1);
  type small is range 0 to 10;
  type small_vector is array (natural range <>) of small;
  constant ci : integer_vector (1 to 3) := (1, 2, 3);
  constant cr : real_vector := real_vector (ci);
  constant c3 : r3 := r3 (ci);
  function to_real (v : integer_vector) return real_vector is
  begin return real_vector (v); end;
begin
  process
    variable i : integer_vector (1 to 3) := (1, 2, 3);
    variable r : real_vector (1 to 3);
    variable vr3 : r3;
    variable m : int2 (0 to 1, 1 to 2) := ((1, 2), (3, 4));
    variable mr : real2 (0 to 1, 1 to 2);
    variable vv : ivv (1 to 2) := ((1, 2), (3, 4));
    variable vr : rvv (1 to 2);
    variable s : small_vector (1 to 3);
  begin
    assert cr = (1.0, 2.0, 3.0) and cr'left = 1 severity failure;
    assert c3 = (1.0, 2.0, 3.0) and c3'left = 3 severity failure;
    r := real_vector (i);
    assert r = (1.0, 2.0, 3.0) severity failure;
    vr3 := r3 (i);
    assert vr3 (3) = 1.0 and vr3 (1) = 3.0 severity failure;
    r := (4.2, 5.9, 7.1);
    i := integer_vector (r);
    assert i = (4, 6, 7) severity failure;
    mr := real2 (m);
    assert mr (0, 2) = 2.0 and mr (1, 1) = 3.0 severity failure;
    vr := rvv (vv);
    assert vr (2)(1) = 3.0 and vr (1)(2) = 2.0 severity failure;
    s := small_vector (i);
    assert s (3) = 7 severity failure;
    assert to_real (i) = (4.0, 6.0, 7.0) severity failure;
    report "ok";
    for k in 1 to 100 loop r := to_real (i); end loop;
    wait;
  end process;
end;
