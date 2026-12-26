entity casewait01 is
end casewait01;

--  Wait statements within control statements whose expression needs the
--  secondary stack.
architecture behav of casewait01 is
  type int_arr is array (natural range <>) of integer;

  function sum (v : int_arr) return integer is
    variable res : integer := 0;
  begin
    for i in v'range loop
      res := res + v (i);
    end loop;
    return res;
  end sum;

  function rev (s : string) return string is
    alias a : string (1 to s'length) is s;
    variable res : string (1 to s'length);
  begin
    for i in a'range loop
      res (s'length + 1 - i) := a (i);
    end loop;
    return res;
  end rev;

  signal cnt : natural := 0;

  procedure proc (signal c : inout natural; a, b : int_arr; name : string) is
  begin
    case sum (a & b) is
      when 10 =>
        wait for 1 ns;
        c <= c + 1;
      when others =>
        wait for 2 ns;
        c <= c + 10;
    end case;
    wait for 0 ns;
    assert rev (name & "x") = "xcba" severity failure;
  end proc;
begin
  process
    variable arr : int_arr (0 to 3) := (4, 9, -3, 11);
    variable str : string (1 to 3) := "abc";
  begin
    --  Discrete expression.
    case sum (arr (1 to 2) & arr (0)) is
      when 10 =>
        wait for 4 ns;
        cnt <= cnt + 1;
      when others =>
        null;
    end case;
    wait for 0 ns;
    assert sum (arr & arr) = 42 severity failure;
    assert cnt = 1 severity failure;

    --  Few strings.
    case rev (str & "d") is
      when "dcba" =>
        wait for 1 ns;
        cnt <= cnt + 1;
      when others =>
        null;
    end case;
    wait for 0 ns;
    assert rev (str & str) = "cbacba" severity failure;
    assert cnt = 2 severity failure;

    --  Many strings.
    case rev (str & "d") is
      when "abcd" | "bcda" | "cdab" | "dabc" =>
        cnt <= 100;
      when "dcba" =>
        wait for 1 ns;
        cnt <= cnt + 1;
      when others =>
        null;
    end case;
    wait for 0 ns;
    assert rev (str & str) = "cbacba" severity failure;
    assert cnt = 3 severity failure;

    --  Loops and if.
    for i in 1 to 3 loop
      if rev (str & "d") = "dcba" then
        wait for 1 ns;
      end if;
      next when rev (str & str) = "cbacba" and i = 2;
      while sum (arr (1 to 2) & arr (0)) + i = 11 loop
        wait for 1 ns;
        exit when rev (str & str) = "cbacba";
      end loop;
      cnt <= cnt + 1;
      wait for 0 ns;
    end loop;
    assert rev (str & str) = "cbacba" severity failure;
    assert cnt = 5 severity failure;

    proc (cnt, arr (0 to 1), arr (2 to 2), str);
    assert rev (str & str) = "cbacba" severity failure;
    assert cnt = 6 severity failure;
    proc (cnt, arr (0 to 1), arr (3 to 3), str);
    assert cnt = 16 severity failure;

    report "end";
    wait;
  end process;
end behav;
