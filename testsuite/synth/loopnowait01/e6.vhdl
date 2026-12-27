entity e6 is port (a : in bit; o : out bit); end;
architecture x of e6 is

begin
process begin for i in 0 to 3 loop exit when a = '1'; end loop; wait; end process;
end;
