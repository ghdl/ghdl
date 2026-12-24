entity myentity is
end myentity;

architecture arch of myentity is
begin
  process
  begin
    report "Hello world";
    wait;
  end process;
end arch;
