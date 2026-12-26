library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity tb_smul01 is
end tb_smul01;

architecture behav of tb_smul01 is
  signal u : unsigned (3 downto 0) := x"0";
  signal s : signed (3 downto 0) := x"0";
  signal n : natural range 0 to 15 := 0;
  signal i : integer range -8 to 7 := 0;
  signal un, nu : unsigned (7 downto 0);
  signal si, si1 : signed (7 downto 0);
  signal nt : natural range 0 to 31 := 0;
  signal it : integer range -16 to 15 := 0;
  signal unt, nut : unsigned (7 downto 0);
  signal sit, ist : signed (7 downto 0);
begin
  dut : entity work.smul01
    port map (u, s, n, i, un, nu, si, si1, nt, it, unt, nut, sit, ist);

  process
  begin
    for a in 0 to 15 loop
      for b in 0 to 15 loop
        u <= to_unsigned (a, 4);
        s <= to_signed (a - 8, 4);
        n <= b;
        i <= b - 8;
        nt <= b + 16;
        it <= b;
        wait for 1 ns;
        assert un = a * b and nu = a * b severity failure;
        assert si = (a - 8) * (b - 8) and si1 = si severity failure;
        assert unt = a * b and nut = a * b severity failure;
        --  B is truncated to 4 bits, so negative if greater than 7.
        assert sit = (a - 8) * ((b + 8) mod 16 - 8) severity failure;
        assert ist = sit severity failure;
      end loop;
    end loop;
    wait;
  end process;
end behav;
