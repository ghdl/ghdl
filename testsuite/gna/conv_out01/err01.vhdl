entity err01 is end;
architecture a of err01 is
  function inv (v : bit_vector) return bit_vector is begin return not v; end;
  procedure ou2 (x : out bit_vector) is begin x (x'left) := '1'; end;
begin
  process
    variable v : bit_vector (3 downto 0);
  begin
    ou2 (inv (x) => v);
    wait;
  end process;
end;
