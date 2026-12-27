entity waitloop01 is
  port (clk : in bit;
        count : out natural);
end;

--  Not synthesizable: a wait statement in a loop.
architecture behav of waitloop01 is
begin
  process is
    variable v : natural := 0;
  begin
    count <= v;
    loop
      wait until clk = '1';
      v := (v + 1) mod 16;
      count <= v;
    end loop;
  end process;
end;
