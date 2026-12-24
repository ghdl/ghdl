--  A package can be the first declaration of a generate statement.
entity pkg_in_gen is
end pkg_in_gen;

architecture behav of pkg_in_gen is
begin
  g1 : for i in 1 to 2 generate
    package p is
      constant c : natural := i * 2;
    end p;
    signal s : bit_vector (1 to p.c);
  begin
    assert s'length = 2 * i severity failure;
  end generate;

  g2 : if true generate
    package p is
      function f return natural;
    end p;
    package body p is
      function f return natural is
      begin
        return 5;
      end f;
    end p;
  begin
    assert p.f = 5 severity failure;
  end generate;
end behav;
