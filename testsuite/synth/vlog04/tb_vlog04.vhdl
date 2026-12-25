library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity tb_vlog04 is
end tb_vlog04;

architecture behav of tb_vlog04 is
  signal a, b : std_logic_vector (3 downto 0);
  signal r : std_logic_vector (13 downto 0);
begin
  dut : entity work.vlog04
    port map (a, b, r);

  process
    variable ua, ub : natural;

    procedure check (idx : natural; val : boolean) is
    begin
      assert (r (idx) = '1') = val
        report "bad result " & natural'image (idx) severity failure;
    end check;
  begin
    for i in -8 to 7 loop
      for j in -8 to 7 loop
        if j /= 0 then
          a <= std_logic_vector (to_signed (i, 4));
          b <= std_logic_vector (to_signed (j, 4));
          wait for 1 ns;
          ua := i mod 16;
          ub := j mod 16;
          check (0, i <= j);
          check (1, i > j);
          check (2, i >= j);
          check (3, i = j);
          check (4, i /= j);
          check (5, a /= "1111");
          check (6, (xor a) = '0');
          check (7, (xor a) = '0');
          check (8, i / j = 2);
          check (9, i rem j = -1);
          check (10, ua mod ub = 1);
          check (11, (-i) mod 16 = ub);
          check (12, (a xnor b) = "0110");
          check (13, (a xnor b) = "1001");
        end if;
      end loop;
    end loop;
    wait;
  end process;
end behav;
