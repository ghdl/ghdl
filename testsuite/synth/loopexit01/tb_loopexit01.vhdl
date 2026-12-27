library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity tb_loopexit01 is
end;

architecture behav of tb_loopexit01 is
  signal x, y : std_logic_vector (7 downto 0);
  signal a, b, c : std_logic_vector (7 downto 0);
begin
  dut : entity work.loopexit01
    port map (x, y, a, b, c);

  process
    variable ea, eb, ec : natural;
    variable stop : boolean;
  begin
    for v in 0 to 2047 loop
      x <= std_logic_vector (to_unsigned ((v * 37) mod 256, 8));
      y <= std_logic_vector (to_unsigned (v mod 256, 8));
      wait for 1 ns;

      --  The same without exit and next.
      ea := 0;
      stop := false;
      for i in 0 to 2 loop
        for j in 0 to 2 loop
          for k in 0 to 2 loop
            stop := stop or (x (i * 3) = '1' and y (k) = '1');
            if not stop then
              ea := ea + 1;
            end if;
          end loop;
          if not stop then
            ea := ea + 16;
          end if;
        end loop;
      end loop;

      eb := 0;
      for i in 0 to 2 loop
        stop := false;
        if y (i) = '0' then
          for j in 0 to 1 loop
            for k in 0 to 3 loop
              stop := stop or x (j * 4 + k) = '1';
              if not stop then
                eb := eb + 1;
              end if;
            end loop;
          end loop;
        end if;
        if not stop then
          eb := eb + 32;
        end if;
      end loop;

      ec := 0;
      for i in 0 to 1 loop
        if y (i) = '0' then
          for j in 0 to 1 loop
            stop := false;
            for k in 0 to 1 loop
              for m in 0 to 1 loop
                stop := stop or x (j * 4 + k * 2 + m) = '1';
                if not stop then
                  ec := ec + 1;
                end if;
              end loop;
              if not stop then
                ec := ec + 4;
              end if;
            end loop;
          end loop;
          ec := ec + 32;
        end if;
      end loop;

      assert unsigned (a) = ea mod 256 report "a" severity failure;
      assert unsigned (b) = eb mod 256 report "b" severity failure;
      assert unsigned (c) = ec mod 256 report "c" severity failure;
    end loop;
    wait;
  end process;
end;
