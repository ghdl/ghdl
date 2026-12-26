--  Slices whose range is a subtype indication as choices.
entity slice_range02 is end;
architecture behav of slice_range02 is
  constant msg : string (1 to 11) := "hello world";
  signal s : string (1 to 5) := "world";
begin
  process
  begin
    case s is
      when msg (positive range 1 to 5) => assert false severity failure;
      when msg (positive range 7 to 11) => null;
      when others => assert false severity failure;
    end case;
    wait;
  end process;
end;
