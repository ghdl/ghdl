--  A value is not evaluated if its condition is statically false.
entity condfalse01 is
  generic (h : natural := 9);
  port (a : in bit_vector (3 downto 0);
        n : in natural range 0 to 3;
        o1, o2 : out bit_vector (3 downto 0);
        o3 : out bit);
end condfalse01;

architecture rtl of condfalse01 is
begin
  process (all)
  begin
    for i in o1'range loop
      o1 (i) <= a (i - 1) when i > 0 else a (n);
    end loop;
  end process;

  process (all)
  begin
    o2 <= "0000";
    for i in o2'range loop
      o2 (i) <= a (i + 1) when i < 3;
    end loop;
  end process;

  process (all)
  begin
    for i in 0 to h loop
      o3 <= a (0) when a (1) = '1' else a (i) when i < 4 else a (n);
    end loop;
  end process;
end rtl;
