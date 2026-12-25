--  Concatenation of null arrays.
entity nullcat01 is
end nullcat01;

architecture behav of nullcat01 is
  subtype null_vec is bit_vector (3 to 0);
  type arr_t is array (0 to 1) of null_vec;
  signal b : bit := '1';

  function len (v : bit_vector) return natural is
  begin
    return v'length;
  end len;
begin
  process
    variable a : arr_t;
    variable e : null_vec;
  begin
    assert len (a (0) & a (1)) = 0 severity failure;
    assert len (e & e & e) = 0 severity failure;
    assert len (e & b & e) = 1 severity failure;
    assert (e & b & a (0) & '0') = "10" severity failure;
    wait;
  end process;
end behav;
