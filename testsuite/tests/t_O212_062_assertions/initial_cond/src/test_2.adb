with Proc;

procedure Test_2 is
   Count : Natural := 0;

   procedure P is
   begin
      Count := Count + 1;
   end P;
begin
   Proc (2, P'Access);
   if Count /= 2 then
      raise Program_Error;
   end if;
end Test_2;

--# proc.adb
--
--  /initial_cond/ l+ ## 0
--  /stmt/         l+ ## 0
