with Counter;
with Proc;

procedure Test_2 is
begin
   Proc (2, Counter.Increment'Access);
   if Counter.Count /= 2 then
      raise Program_Error;
   end if;
end Test_2;

--# proc.adb
--
--  /initial_cond/ l+ ## 0
--  /stmt/         l+ ## 0
