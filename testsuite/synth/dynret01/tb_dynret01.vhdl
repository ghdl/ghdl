entity tb_dynret01 is
end tb_dynret01;

library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

architecture behav of tb_dynret01 is
  signal v, o1, o2, o3, o4 : std_logic_vector (7 downto 0);
  signal c, d : std_logic;
begin
  dut : entity work.dynret01
    port map (v, c, d, o1, o2, o3, o4);

  process
    procedure flip (variable r : inout std_logic_vector; w : natural) is
    begin
      for i in 0 to w - 1 loop
        r (i) := not r (i);
      end loop;
    end flip;

    variable r1, r2, r3, r4 : std_logic_vector (7 downto 0);
  begin
    for n in 0 to 1023 loop
      v <= std_logic_vector (to_unsigned (n mod 256, 8));
      if (n / 256) mod 2 = 1 then
        c <= '1';
      else
        c <= '0';
      end if;
      if n / 512 = 1 then
        d <= '1';
      else
        d <= '0';
      end if;
      wait for 1 ns;

      r1 := v;
      if c = '0' then
        if d = '1' then
          flip (r1, 3);
        else
          flip (r1, 5);
        end if;
      end if;

      r2 := v;
      for i in 1 to 4 loop
        exit when c = '1' and i = 3;
        flip (r2, i);
        if d = '0' then
          flip (r2, i + 4);
        end if;
      end loop;

      r3 := v;
      for i in 1 to 7 loop
        if i = 7 then
          flip (r3, 7);
        elsif c = '1' and v (i) = '1' then
          exit;
        else
          flip (r3, i + 1);
        end if;
      end loop;

      r4 := v;
      if c = '1' then
        flip (r4, 5);
      end if;

      assert o1 = r1 severity failure;
      assert o2 = r2 severity failure;
      assert o3 = r3 severity failure;
      assert o4 = r4 severity failure;
    end loop;
    wait;
  end process;
end behav;
