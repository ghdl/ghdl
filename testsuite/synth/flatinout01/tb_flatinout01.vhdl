library ieee;
use ieee.std_logic_1164.all;

entity tb_flatinout01 is
end tb_flatinout01;

architecture behav of tb_flatinout01 is
  signal en : std_logic_vector (2 downto 0);
  signal q0, q1, p : std_logic_vector (3 downto 0);
begin
  dut : entity work.flatinout01
    port map (en, "0001", "0110", "1100", q0, q1, p);

  process
    procedure check (e : std_logic_vector (2 downto 0);
                     v : std_logic_vector (3 downto 0)) is
    begin
      en <= e;
      wait for 1 ns;
      assert p = v and q0 = v and q1 = v severity failure;
    end check;
  begin
    p <= (others => 'Z');
    check ("001", "0001");
    check ("010", "0110");
    check ("100", "1100");
    check ("000", "ZZZZ");
    check ("110", "X1X0");
    p <= "1010";
    check ("000", "1010");
    wait;
  end process;
end behav;
