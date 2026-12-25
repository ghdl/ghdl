library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity tb_shift02 is
end tb_shift02;

architecture behav of tb_shift02 is
  signal v : std_logic_vector (3 downto 0) := x"0";
  signal n : integer range -6 to 6 := 0;
  signal un_sll, un_srl, un_sla, un_sra : unsigned (3 downto 0);
  signal sg_sll, sg_srl, sg_sla, sg_sra : signed (3 downto 0);
begin
  dut : entity work.shift02
    port map (v, n, un_sll, un_srl, un_sla, un_sra, sg_sll, sg_srl, sg_sla, sg_sra);

  process
    variable l, r, a : std_logic_vector (3 downto 0);
  begin
    for i in 0 to 15 loop
      for j in -6 to 6 loop
        v <= std_logic_vector (to_unsigned (i, 4));
        n <= j;
        wait for 1 ns;
        --  L: shift left by J, R: shift right by J, A: arithmetic shift right.
        for k in 0 to 3 loop
          l (k) := '0';
          r (k) := '0';
          a (k) := v (3) when j > 0 else '0';
          if k - j >= 0 and k - j <= 3 then
            l (k) := v (k - j);
          end if;
          if k + j >= 0 and k + j <= 3 then
            r (k) := v (k + j);
            a (k) := v (k + j);
          end if;
        end loop;
        assert un_sll = unsigned (l) and un_sla = unsigned (l) severity failure;
        assert un_srl = unsigned (r) and un_sra = unsigned (r) severity failure;
        assert sg_sll = signed (l) severity failure;
        assert sg_srl = signed (r) severity failure;
        assert sg_sra = signed (a) severity failure;
        if j >= 0 then
          assert sg_sla = signed (l) severity failure;
        else
          assert sg_sla = shift_right (signed (v), -j) severity failure;
        end if;
      end loop;
    end loop;
    wait;
  end process;
end behav;
