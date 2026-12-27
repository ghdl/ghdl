entity waitloop02 is
  port (a : in natural range 0 to 3;
        we : in bit;
        d : in natural;
        q : out natural);
end;

--  Not synthesizable: a wait statement which is not the first statement.
architecture behav of waitloop02 is
begin
  process is
    type mem_t is array (0 to 3) of natural;
    variable mem : mem_t;
  begin
    for i in mem_t'range loop
      mem (i) := 0;
    end loop;
    loop
      wait on a, we, d;
      if we = '1' then
        mem (a) := d;
      else
        q <= mem (a);
      end if;
    end loop;
  end process;
end;
