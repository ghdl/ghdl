--  An actual procedure with wait statements, called by a generic package.
package gensuspend01_pkg is
  generic (procedure wr (n : natural));

  type kind is (k_for, k_while, k_loop, k_if, k_elsif, k_else, k_case,
                k_nested, k_fwd, k_local, k_recurse, k_exit);

  procedure run (k : kind);
  procedure fwd (n : natural);
end gensuspend01_pkg;

package body gensuspend01_pkg is
  --  Without separate declaration.
  procedure local (n : natural) is
  begin
    if n > 0 then
      wr (n);
    end if;
  end local;

  procedure recurse (n : natural) is
  begin
    if n > 0 then
      wr (n);
      recurse (n - 1);
    end if;
  end recurse;

  procedure run (k : kind)
  is
    variable v : natural := 0;

    procedure inner (n : natural) is
    begin
      for i in 1 to n loop
        wr (i);
      end loop;
    end inner;
  begin
    --  Each choice calls WR 3 times.
    case k is
      when k_for =>
        for i in 1 to 3 loop
          wr (i);
        end loop;
      when k_while =>
        while v < 3 loop
          v := v + 1;
          wr (v);
        end loop;
      when k_loop =>
        loop
          v := v + 1;
          exit when v = 4;
          wr (v);
        end loop;
      when k_if | k_elsif | k_else =>
        if k = k_if then
          wr (1);
          wr (2);
        elsif k = k_elsif then
          wr (1);
          wr (2);
        else
          wr (1);
          wr (2);
        end if;
        wr (3);
      when k_case =>
        for i in 1 to 4 loop
          case i is
            when 1 | 2 => wr (i);
            when 3 => null;
            when others => wr (i);
          end case;
        end loop;
      when k_nested =>
        inner (3);
      when k_fwd =>
        for i in 1 to 3 loop
          fwd (i);
        end loop;
      when k_local =>
        for i in 0 to 3 loop
          local (i);
        end loop;
      when k_recurse =>
        recurse (3);
      when k_exit =>
        for i in 1 to 10 loop
          next when i mod 2 = 0;
          wr (i);
          exit when i = 5;
        end loop;
    end case;
  end run;

  procedure fwd (n : natural) is
  begin
    if n > 0 then
      wr (n);
    end if;
  end fwd;
end gensuspend01_pkg;

entity gensuspend01 is
end gensuspend01;

architecture behav of gensuspend01 is
  signal no_wait_done : boolean := false;
begin
  --  The actual has a wait statement.
  process
    variable count : natural := 0;

    procedure my_wr (n : natural) is
    begin
      count := count + 1;
      wait for 10 ns;
    end my_wr;

    package pkg is new work.gensuspend01_pkg generic map (wr => my_wr);

    procedure from_proc is
    begin
      for i in 1 to 2 loop
        pkg.run (pkg.k_for);
      end loop;
    end from_proc;

    variable start : time;
  begin
    for k in pkg.kind loop
      count := 0;
      start := now;
      pkg.run (k);
      assert count = 3
        report "bad count for " & natural'image (pkg.kind'pos (k))
        severity failure;
      assert now = start + 30 ns
        report "bad time for " & natural'image (pkg.kind'pos (k))
        severity failure;
    end loop;

    start := now;
    from_proc;
    assert now = start + 60 ns report "bad time for from_proc"
      severity failure;

    assert no_wait_done severity failure;
    report "end of test";
    wait;
  end process;

  --  The actual has no wait statement: no time elapses.  This is also possible
  --  in a process with a sensitivity list.
  process (no_wait_done)
    variable count : natural := 0;

    procedure my_wr (n : natural) is
    begin
      count := count + 1;
    end my_wr;

    package pkg is new work.gensuspend01_pkg generic map (wr => my_wr);
  begin
    if not no_wait_done then
      for k in pkg.kind loop
        count := 0;
        pkg.run (k);
        assert count = 3 severity failure;
      end loop;
      assert now = 0 ns severity failure;
      no_wait_done <= true;
    end if;
  end process;
end behav;
