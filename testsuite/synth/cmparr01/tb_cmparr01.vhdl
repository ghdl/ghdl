library ieee;
use ieee.std_logic_1164.all;

entity tb_cmparr01 is
end tb_cmparr01;

architecture behav of tb_cmparr01 is
  type vector is record
    a, a2 : std_logic_vector (2 downto 0);
    b : std_logic_vector (0 to 4);
    o : std_logic_vector (0 to 63);
  end record;
  type vector_array is array (natural range <>) of vector;
  constant vectors : vector_array :=
    (("000", "000", "00000",
      x"c35c3c33c53cc3c3"),
     ("000", "111", "00011",
      x"c3cc3c33c53cc3c3"),
     ("000", "001", "00000",
      x"c3cc3c33c53cc3c3"),
     ("000", "011", "01100",
      x"c3cc33c3c5c3c3c3"),
     ("000", "010", "01101",
      x"c3cc33c3c5c3c3c3"),
     ("001", "001", "00101",
      x"c35c3c33c53cc3c3"),
     ("001", "110", "01000",
      x"c3cc3c33c5c3c3c3"),
     ("001", "010", "00100",
      x"c3cc3c33c53cc3c3"),
     ("001", "011", "01100",
      x"c3cc33c3c5c3c3c3"),
     ("001", "010", "01101",
      x"c3cc33c3c5c3c3c3"),
     ("010", "010", "01010",
      x"c35c3c33c53cc33c"),
     ("010", "101", "01101",
      x"c3cc33c3c53cc33c"),
     ("010", "011", "01000",
      x"c3cc3c33c53cc33c"),
     ("010", "011", "01100",
      x"c3cc33c3c53cc33c"),
     ("010", "010", "01101",
      x"c35c33c3c53cc33c"),
     ("011", "011", "01111",
      x"c35c33c3c53cc33c"),
     ("011", "100", "10010",
      x"c3cc33c3c5c3c33c"),
     ("011", "100", "01100",
      x"c3cc33c3c53cc33c"),
     ("011", "011", "01100",
      x"c35c33c3c53cc33c"),
     ("011", "010", "01101",
      x"c33c33c3c53cc33c"),
     ("100", "100", "10000",
      x"c353c3c3c53c3cc3"),
     ("100", "011", "10111",
      x"c333c3c3c53c3cc3"),
     ("100", "101", "10000",
      x"c3c3c3c3c53c3cc3"),
     ("100", "011", "01100",
      x"3c33c3c3c53c3cc3"),
     ("100", "010", "01101",
      x"3c33c3c3c53c3cc3"),
     ("101", "101", "10101",
      x"c353c3c3c53c3cc3"),
     ("101", "010", "11100",
      x"c333c3c3c5c33cc3"),
     ("101", "110", "10100",
      x"c3c3c3c3c53c3cc3"),
     ("101", "011", "01100",
      x"3c33c3c3c53c3cc3"),
     ("101", "010", "01101",
      x"3c33c3c3c53c3cc3"),
     ("110", "110", "11010",
      x"c353c3c3c53c3c3c"),
     ("110", "001", "00001",
      x"3c33cc33c53c3c3c"),
     ("110", "111", "11000",
      x"c3c3c3c3c53c3c3c"),
     ("110", "011", "01100",
      x"3c33c3c3c53c3c3c"),
     ("110", "010", "01101",
      x"3c33c3c3c53c3c3c"),
     ("111", "111", "11111",
      x"c353c3c3c53c3c3c"),
     ("111", "000", "00110",
      x"3c33cc33c53c3c3c"),
     ("111", "000", "11100",
      x"c333c3c3c53c3c3c"),
     ("111", "011", "01100",
      x"3c33c3c3c53c3c3c"),
     ("111", "010", "01101",
      x"3c33c3c3c53c3c3c"));
  signal a, a2 : std_logic_vector (2 downto 0);
  signal b : std_logic_vector (0 to 4);
  signal o : std_logic_vector (0 to 63);
begin
  dut: entity work.cmparr01
    port map (a, a2, b, o);

  process
  begin
    for i in vectors'range loop
      a <= vectors (i).a;
      a2 <= vectors (i).a2;
      b <= vectors (i).b;
      wait for 1 ns;
      for j in o'range loop
        assert o (j) = vectors (i).o (j)
          report "vector " & natural'image (i) & ", output "
          & natural'image (j) severity error;
      end loop;
    end loop;
    wait;
  end process;
end behav;
