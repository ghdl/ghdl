library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity tb_vlog03 is
end tb_vlog03;

architecture behav of tb_vlog03 is
  signal a, b, orem, omod, omodc, omodn : std_logic_vector (3 downto 0);
begin
  dut : entity work.vlog03
    port map (a, b, orem, omod, omodc, omodn);

  process
  begin
    for i in -8 to 7 loop
      for j in -8 to 7 loop
        if j /= 0 then
          a <= std_logic_vector (to_signed (i, 4));
          b <= std_logic_vector (to_signed (j, 4));
          wait for 1 ns;
          assert to_integer (signed (orem)) = i rem j severity failure;
          assert to_integer (signed (omod)) = i mod j severity failure;
          assert to_integer (signed (omodc)) = i mod 5 severity failure;
          assert to_integer (signed (omodn)) = i mod (-3) severity failure;
        end if;
      end loop;
    end loop;
    wait;
  end process;
end behav;
