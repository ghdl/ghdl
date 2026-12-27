
entity constbit is end;
architecture a of constbit is
  constant c1 : bit_vector := "01";
  constant c2 : bit_vector := c1 & "1";
  constant c3 : bit_vector := (1 => '1', 0 => '0');
  constant c4 : bit_vector := ('1', '1');
  constant c5 : bit_vector := c4;
  constant c6 : bit := c1 (1);
  constant c7 : natural := c1'length;
  constant c8 : bit_vector := c2 (0 to 1);
  constant c9 : bit_vector (1 downto 0) := c1;
  constant ca : boolean := c1 = "01";
  constant cb : boolean := c1 = c4;
  constant cc : string := "abc" & 'd';
  constant cd : character := cc (2);
  type vv is array (natural range <>) of bit_vector (1 downto 0);
  constant ce : vv := (c1, c4);
  constant cf : natural := c1'left + 5;
  constant cg : bit_vector (1 to 3) := c1 & bit'('1');
  constant ch : bit_vector (c1'range) := "10";
  signal s : bit_vector (0 to 1) := "11";
  signal b3 : bit_vector (0 to 2) := "011"; signal n : natural := 2;
  signal l : bit := '1';
  function ts (v : bit_vector) return string is variable r : string (1 to v'length); variable k : natural := 0; begin for i in v'range loop k := k + 1; if v (i) = '1' then r (k) := '1'; else r (k) := '0'; end if; end loop; return r; end ts;
  function f (v : bit_vector (1 downto 0)) return natural is begin return v'left; end f;
begin
  process
    variable b : bit_vector (1 to c1'length);
  begin
   s <= "01";
   wait for 1 ns;
   case s is when c1 => null; when others => report "others" severity failure; end case;
   case b3 is when c2 => report "c2"; when others => null; end case;
   case n is when c7 => report "c7"; when others => null; end case;

   case s is when c9 => report "c9"; when "11" => report "11"; when others => null; end case;
   assert bit'image (c6)
     & integer'image (c7)
     & ts (c8)
     & ts (c9)
     & boolean'image (ca)
     & boolean'image (cb)
     & cc
     & cd
     & ts (ce (1))
     & integer'image (cf)
     & ts (cg)
     & ts (ch)
     & ts (c5)
     & ts (c3)
     & integer'image (f (c1))
     & integer'image (b'length)
     = "'1'20101truefalseabcdb11501110110112" severity failure;
   wait;
  end process;
end;
