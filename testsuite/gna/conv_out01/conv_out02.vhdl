library ieee; use ieee.std_logic_1164.all; use ieee.numeric_std.all;
entity conv_out02 is end;
architecture a of conv_out02 is
  subtype s4 is signed (4 downto 1); subtype v4 is std_logic_vector (3 downto 0);
  function f (v : s4) return v4 is begin return not std_logic_vector (v); end;
  function g (v : v4) return s4 is begin return signed (not v); end;
  procedure p0 (o0 : inout v4) is begin o0 := o0 xor "0001"; end;
begin
  process
    variable v0 : s4 := "1100";
  begin
    p0 (signed (o0) => f (v0)); assert v0 = "0010" severity failure;
    p0 (g (o0) => std_logic_vector (v0)); assert v0 = "1100" severity failure;
    p0 (signed (o0) => std_logic_vector (v0)); assert v0 = "1101" severity failure;
    p0 (g (o0) => f (v0)); assert v0 = "1100" severity failure;
    wait;
  end process;
end;
