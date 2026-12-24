use std.textio.all;
entity null_acc is end;
architecture behav of null_acc is
begin
  process
    type rec is record a, b : integer; end record;
    type rec_acc is access rec;
    variable r : rec_acc;
    variable i : integer;
  begin
    i := r.b;
    wait;
  end process;
end;
