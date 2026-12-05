library ieee;
use ieee.math_real.all;
use std.textio.all;
use std.env.all;

entity arctan_bench is
	generic (
		N : natural := 30
	);
end arctan_bench;

architecture simu of arctan_bench is
begin

	process
		variable x : real;
		variable y : real;
		variable l : line;
	begin
		for i in 0 to N loop
			x := (1.0 / 2.0) ** i;
			y := arctan(x);
			--write(l, "N=" & to_string(i) & "         1/2^N  = " & to_string(x));
			--writeline(output, l);
			write(l, "N=" & to_string(i) & "  arctan(1/2^N) = " & to_string(y));
			writeline(output, l);
                        assert abs (x - y) < x severity failure;
		end loop;
		finish;
	end process;

end architecture;
