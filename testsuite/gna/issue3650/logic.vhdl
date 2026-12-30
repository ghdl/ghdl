--  Logical operators of ieee.std_logic_1164, computed by the run-time.
library ieee;
use ieee.std_logic_1164.all;

entity logic is
end;

architecture behav of logic is
  --  The elements of V, whose range must be (1 to length).
  procedure check (v : std_ulogic_vector; e : std_ulogic_vector) is
  begin
    assert v'left = 1 and v'right = e'length and v'ascending
      report "bad bounds" severity failure;
    assert v = e report "bad value" severity failure;
  end;
begin
  process
    --  Variables, so that nothing is computed during analysis.
    variable a : std_ulogic_vector (7 downto 0) := "0011HL1X";
    variable b : std_ulogic_vector (0 to 7) := "0101LHZ0";
    variable n : std_ulogic_vector (1 to 0);
    variable x, y : std_ulogic;
  begin
    check (a and b, "000100X0");
    check (a nand b, "111011X1");
    check (a or b, "0111111X");
    check (a nor b, "1000000X");
    check (a xor b, "011011XX");
    check (a xnor b, "100100XX");
    check (not a, "1100010X");
    check (n and n, "");
    check (not n, "");

    --  The scalar operators agree with the vector ones for every pair.
    for i in std_ulogic loop
      for j in std_ulogic loop
        x := i;
        y := j;
        check (std_ulogic_vector'(1 => x) and std_ulogic_vector'(1 => y),
               (1 => x and y));
        check (std_ulogic_vector'(1 => x) nor std_ulogic_vector'(1 => y),
               (1 => x nor y));
        check (std_ulogic_vector'(1 => x) xor std_ulogic_vector'(1 => y),
               (1 => x xor y));
        check (not std_ulogic_vector'(1 => x), (1 => not x));
        assert (x and y) = (y and x) and (x nand y) = not (x and y)
          and (x nor y) = not (x or y) and (x xnor y) = not (x xor y)
          report "bad scalar" severity failure;
      end loop;
    end loop;
    x := 'U';
    y := '-';
    assert (x and y) = 'U' and (x or y) = 'U' report "bad U"
      severity failure;
    report "logic done";
    wait;
  end process;
end;
