entity e1 is port (a : in bit; o : out bit); end;
architecture x of e1 is

begin
process begin loop o <= a; end loop; end process;
end;
