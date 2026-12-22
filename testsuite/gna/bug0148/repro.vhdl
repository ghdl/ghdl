library ieee;
use ieee.std_logic_1164.all;

entity follower is
  port (a, b : in std_ulogic;
        qa, qb : out std_ulogic);
end entity;

architecture rtl of follower is
begin
  p : process (all) is
    --  B is read only by a callee of a callee.
    procedure drive_b is
    begin
      qb <= b;
    end procedure;

    --  A is read only by a callee.
    procedure drive is
    begin
      qa <= a;
      drive_b;
    end procedure;
  begin
    drive;
  end process;
end architecture;

library ieee;
use ieee.std_logic_1164.all;

entity repro is
end entity;

architecture sim of repro is
  signal a, b : std_ulogic := '0';
  signal qa, qb : std_ulogic_vector(0 to 2);
begin
  --  The sensitivity list is extracted for each instance.
  g : for i in qa'range generate
    u : entity work.follower
      port map (a => a, b => b, qa => qa(i), qb => qb(i));
  end generate;

  process is
  begin
    wait for 1 ns;
    assert qa = "000" and qb = "000" severity failure;

    a <= '1';
    wait for 1 ns;
    assert qa = "111"
      report "qa = " & to_string(qa) & " (expected 111)" severity failure;
    assert qb = "000" severity failure;

    b <= '1';
    wait for 1 ns;
    assert qb = "111"
      report "qb = " & to_string(qb) & " (expected 111)" severity failure;
    wait;
  end process;
end architecture;
