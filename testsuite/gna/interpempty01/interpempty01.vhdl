entity interpempty01 is
end interpempty01;

--  Statements with an empty branch or body.
architecture behav of interpempty01 is
  signal s : integer := 3;
  signal cnt : integer := 0;

  procedure proc (v : inout integer) is
  begin
    if s = 3 then
    else
      v := 0;
    end if;
    v := v + 1;
  end proc;
begin
  process
    variable v : integer := 0;
  begin
    case s is
      when 0 =>
        v := 100;
      when others =>
    end case;
    v := v + 1;

    if s = 3 then
    else
      v := 100;
    end if;
    v := v + 1;

    if s = 0 then
      v := 100;
    elsif s = 3 then
    end if;
    v := v + 1;

    for i in 0 to 3 loop
    end loop;
    v := v + 1;

    for i in 0 to 3 loop
      case i is
        when 0 | 2 =>
        when others =>
          v := v + 1;
      end case;
    end loop;

    while v < 0 loop
    end loop;

    proc (v);
    cnt <= v;
    wait;
  end process;

  process
  begin
    wait for 1 ns;
    assert cnt = 7 report "bad value: " & integer'image (cnt)
      severity failure;
    wait;
  end process;
end behav;
