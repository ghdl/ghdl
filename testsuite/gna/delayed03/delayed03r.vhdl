library ieee; use ieee.std_logic_1164.all;
entity delayed03r is end;
architecture a of delayed03r is
  signal s : std_logic := 'H'; signal v : std_logic_vector (0 to 1) := "00";
begin
  s <= 'L'; v <= "HH"; v <= "0Z";
  s <= '0' when v'delayed = "LL";
  process begin
    assert s'last_value = s and v'last_value = v and s'delayed = s and v'delayed (1 ns) = v report to_string (s'last_value) & to_string (v'last_value) severity failure;
    report "done"; wait;
  end process;
end;
