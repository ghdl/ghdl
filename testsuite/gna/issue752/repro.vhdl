entity repro is
  generic (len : natural := 16 * 1024 * 1024);
end repro;

architecture behav of repro is
begin
  process
    type str_acc is access string;
    type bv_acc is access bit_vector;
    type mat is array (natural range <>, natural range <>) of bit;
    type mat_acc is access mat;
    type pair is record
      a : natural;
      b : bit_vector (1 to 3);
    end record;
    type pair_vec is array (natural range <>) of pair;
    type pair_acc is access pair_vec;
    constant n : natural := len / 4;
    subtype nibble is string (1 to n);
    constant k : natural := len / len + 4;

    variable s, s2 : str_acc;
    variable v : bv_acc;
    variable m : mat_acc;
    variable p : pair_acc;
    variable calls : natural := 0;

    impure function next_value return natural is
    begin
      calls := calls + 1;
      return calls;
    end next_value;
  begin
    --  The object is too large for a temporary on the stack.
    s := new string'(1 to len => 'x');
    assert s'left = 1 and s'right = len severity failure;
    assert s (1) = 'x' and s (len) = 'x' severity failure;

    v := new bit_vector'(len - 1 downto 0 => '1');
    assert v'left = len - 1 and v'right = 0 severity failure;
    assert not v'ascending severity failure;
    assert v (0) = '1' and v (len - 1) = '1' severity failure;

    s2 := new nibble'(3 => 'c', 4 to 5 => 'd', 2 => 'b', others => 'e');
    assert s2'left = 1 and s2'right = n severity failure;
    assert s2.all (1 to 6) = "ebcdde" severity failure;

    s2 := new nibble'(1 => 'a', others => 'z');
    assert s2'left = 1 and s2'right = n severity failure;
    assert s2 (1) = 'a' and s2 (n) = 'z' severity failure;

    --  The bounds come from the qualification subtype ...
    s2 := new nibble'(k to k + n - 1 => 'r');
    assert s2'left = 1 and s2'right = n severity failure;
    --  ... or from the choices.
    s2 := new string'(k to k + n => 's');
    assert s2'left = k and s2'right = k + n severity failure;
    s2 := new nibble'(others => 'a');

    --  The aggregate reads the previous object.
    s2 := new string'(1 to n => s2 (1));
    assert s2 (1) = 'a' and s2 (n) = 'a' severity failure;

    s2 := new string'(n to 1 => 'n');
    assert s2'length = 0 and s2'left = n and s2'right = 1 severity failure;

    m := new mat'(0 to n / 1024 => (0 to 1023 => '1'));
    assert m'length (1) = n / 1024 + 1 severity failure;
    assert m'length (2) = 1024 severity failure;
    assert m (n / 1024, 1023) = '1' severity failure;

    p := new pair_vec'(0 to n => (a => next_value, b => "101"));
    assert p'length = n + 1 and calls = n + 1 severity failure;
    assert p (n).b = "101" severity failure;

    report "done";
    wait;
  end process;
end behav;
