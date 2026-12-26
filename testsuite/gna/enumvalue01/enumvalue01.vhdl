--  'value of extended identifiers, rem of time during elaboration.
entity enumvalue01 is
end enumvalue01;

architecture behav of enumvalue01 is
  type my_enum is (red, \Red\, \a B\, 'x');

  function val (s : string) return my_enum is
  begin
    return my_enum'value (s);
  end val;

  function rem_time (a, b : time) return time is
  begin
    return a rem b;
  end rem_time;

  constant c1 : my_enum := val ("\Red\");
  constant c2 : my_enum := my_enum'value ("\a B\");
  constant t : time := rem_time (-10 ns, 3 ns);
begin
  process
    variable v : my_enum;
  begin
    assert c1 = \Red\ and c2 = \a B\ severity failure;
    assert val (" RED ") = red severity failure;
    assert val ("'x'") = 'x' severity failure;
    for i in my_enum loop
      v := val (my_enum'image (i));
      assert v = i severity failure;
    end loop;
    assert t = -1 ns severity failure;
    wait;
  end process;
end behav;
