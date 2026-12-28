library ieee;
use ieee.std_logic_1164.all;

entity tb_inoutreg is
end;

architecture behav of tb_inoutreg is
  signal clk, rst, en : std_logic := '0';
  signal d, q : std_logic_vector (3 downto 0) := "0000";
begin
  dut : entity work.inoutreg port map (clk, rst, en, d, q);

  process
    --  Expected value of Q.
    variable m : std_logic_vector (3 downto 0);
    variable last : std_logic := '0';
    variable r : natural := 7;

    impure function rnd (max : natural) return natural is
    begin
      r := (r * 75 + 74) mod 65537;
      return (r / 7) mod max;
    end rnd;

    function to_sl (v : boolean) return std_logic is
    begin
      if v then
        return '1';
      else
        return '0';
      end if;
    end to_sl;
  begin
    rst <= '1';
    wait for 1 ns;
    m := "0000";
    for i in 1 to 500 loop
      last := clk;
      case rnd (5) is
        when 0 | 1 => clk <= not clk;
        when 2 => rst <= to_sl (rnd (4) = 0);
        when 3 => en <= to_sl (rnd (2) = 0);
        when others =>
          for k in d'range loop
            d (k) <= to_sl (rnd (2) = 0);
          end loop;
      end case;
      wait for 1 ns;
      if rst = '1' then
        m := "0000";
      elsif clk = '1' and last = '0' and en = '1' then
        m := d;
      end if;
      assert q = m report "mismatch at step " & integer'image (i)
        severity failure;
    end loop;
    report "done";
    wait;
  end process;
end;
