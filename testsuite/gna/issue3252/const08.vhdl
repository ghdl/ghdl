library ieee; use ieee.std_logic_1164.all;
entity const08 is end;
architecture a of const08 is
  constant c1 : std_logic_vector := "01";
  constant c2 : std_logic_vector := c1 & "1";
  constant c3 : std_logic_vector := (1 => '1', 0 => '0');
  constant c4 : std_logic_vector := ('1', '1');
  constant c5 : std_logic_vector := c4;
  constant c6 : std_logic := c1 (1);
  constant c7 : natural := c1'length;
  constant c8 : std_logic_vector := c2 (0 to 1);
  constant c9 : std_logic_vector (1 downto 0) := c1;
  constant ca : boolean := c1 = "01";
  constant cb : boolean := c1 = c4;
  constant cc : string := "abc" & 'd';
  constant cd : character := cc (2);
  type vv is array (natural range <>) of std_logic_vector (1 downto 0);
  constant ce : vv := (c1, c4);
  constant cf : natural := c1'left + 5;
  constant cg : std_logic_vector (1 to 3) := (c1, '1');
  constant ch : std_logic_vector (c1'range) := "10";
  signal s : std_logic_vector (0 to 1) := "11";
  signal n : natural := 2;
  signal l : std_logic := '1';
  function f (v : std_logic_vector (1 downto 0)) return natural is begin return v'left; end f;
begin
  process
    variable b : bit_vector (1 to c1'length);
  begin
   s <= "01";
   wait for 1 ns;
   case s is when c1 => null; when c4 | "UU" => report "c4" severity failure; when others => report "others" severity failure; end case;
   case s & '1' is when c2 => report "c2"; when others => null; end case;
   case n is when c7 => report "c7"; when others => null; end case;
   case l is when c6 => report "c6"; when others => null; end case;
   case s is when c9 => report "c9"; when "11" => report "11"; when others => null; end case;
   assert std_logic'image (c6)
     & integer'image (c7)
     & to_string (c8)
     & to_string (c9)
     & boolean'image (ca)
     & boolean'image (cb)
     & cc
     & cd
     & to_string (ce (1))
     & integer'image (cf)
     & to_string (cg)
     & to_string (ch)
     & to_string (c5)
     & to_string (c3)
     & integer'image (f (c1))
     & integer'image (b'length)
     = "'1'20101truefalseabcdb11501110110112" severity failure;
   wait;
  end process;
end;
