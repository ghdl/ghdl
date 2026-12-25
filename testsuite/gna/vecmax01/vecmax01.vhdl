entity vecmax01 is end; architecture x of vecmax01 is
 function f (n : natural) return integer_vector is variable r : integer_vector (1 to n); begin for i in r'range loop r (i) := (i * 7) mod 5; end loop; return r; end;
 type en is (a, b, c); type ena is array (natural range <>) of en; type ra is array (positive range <>) of real;
 signal s : bit_vector (0 to 3) := "0100"; constant nl : integer_vector (1 to 0) := (others => 0);
begin process variable v : integer_vector (3 downto 0) := (4, 8, -3, 2); begin
 assert maximum (f (4)) = 4 and minimum (f (4)) = 1 and maximum (v (2 downto 0)) = 8 and minimum (v) = -3 severity failure;
 assert maximum (ena'(b, a, c, a)) = c and minimum (ena'(0 => b)) = b and maximum (ra'(1.0, 3.5)) = 3.5 severity failure;
 assert maximum (s) = '1' and minimum (s) = '0' and maximum (bit_vector'("00")) = '0' and minimum (string'("hello")) = 'e' severity failure;
 assert maximum (nl) = integer'low and minimum (integer_vector'(1 to 0 => 0)) = integer'high severity failure;
 assert maximum (v & 77) = 77 and maximum (time_vector'(1 ns, 3 us)) = 3 us and maximum (boolean_vector'(false, true)) severity failure;
 assert maximum (string'("abc"), string'("abd")) = "abd" and maximum (integer_vector'(1, 2), integer_vector'(0 => 1)) = (1, 2) severity failure;
 wait; end process; end;
