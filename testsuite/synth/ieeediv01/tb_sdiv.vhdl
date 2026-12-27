library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity tb_sdiv is
end;

architecture behav of tb_sdiv is
  signal a : std_logic_vector (2 downto 0);
  signal b : std_logic_vector (4 downto 0);
  signal o0, o1, o2, o3, o4, o5, o6 : std_logic_vector (2 downto 0);
begin
  dut : entity work.sdiv port map (a, b, o0, o1, o2, o3, o4, o5, o6);

  process
    variable v : signed (2 downto 0);
    variable i : integer;
    variable d : signed (2 downto 0);
    procedure check (o : std_logic_vector; exp : signed) is
    begin
      assert signed (o) = exp
        report "error for a=" & integer'image (to_integer (v))
          & " i=" & integer'image (i) severity failure;
    end check;
  begin
    for x in -4 to 3 loop
      for y in -16 to 15 loop
        v := to_signed (x, 3);
        i := y;
        a <= std_logic_vector (v);
        b <= std_logic_vector (to_signed (y, 5));
        wait for 1 ns;
        check (o0, v / 4);
        check (o1, v mod 9);
        if y /= 0 then
          check (o2, v / y);
          check (o3, v mod y);
        else
          check (o2, v / 1);
          check (o3, v mod 1);
        end if;
        if x = 0 then
          d := "001";
        else
          d := v;
        end if;
        check (o4, 100 / d);
        check (o5, (-8) / d);
        if y /= 0 then
          check (o6, y / d);
        else
          check (o6, 1 / d);
        end if;
      end loop;
    end loop;
    report "done";
    wait;
  end process;
end;
