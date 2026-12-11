--  devices-usb-hid.adb: USB keyboards and pointing devices.
--  Copyright (C) 2026 streaksu
--
--  This program is free software: you can redistribute it and/or modify
--  it under the terms of the GNU General Public License as published by
--  the Free Software Foundation, either version 3 of the License, or
--  (at your option) any later version.
--
--  This program is distributed in the hope that it will be useful,
--  but WITHOUT ANY WARRANTY; without even the implied warranty of
--  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
--  GNU General Public License for more details.
--
--  You should have received a copy of the GNU General Public License
--  along with this program.  If not, see <http://www.gnu.org/licenses/>.

with System.Address_To_Access_Conversions;
with Arch.Clocks;
with Time; use Time;
with Scheduler;

package body Devices.USB.HID with SPARK_Mode => Off is
   package C1 is new System.Address_To_Access_Conversions (HID_Group);

   --  Set 1 scancodes of the keys of the Keyboard page, from Microsoft's USB
   --  HID to PS/2 Scan Code Translation Table, revised 4/2/2004. Pause, at
   --  16#48#, has a sequence of its own.
   Pause_Usage : constant := 16#48#;
   Key_Codes : constant array (Unsigned_8 range 0 .. 16#E7#) of Scancode :=
      [16#04# => 16#1E#, 16#05# => 16#30#, 16#06# => 16#2E#,
       16#07# => 16#20#, 16#08# => 16#12#, 16#09# => 16#21#,
       16#0A# => 16#22#, 16#0B# => 16#23#, 16#0C# => 16#17#,
       16#0D# => 16#24#, 16#0E# => 16#25#, 16#0F# => 16#26#,
       16#10# => 16#32#, 16#11# => 16#31#, 16#12# => 16#18#,
       16#13# => 16#19#, 16#14# => 16#10#, 16#15# => 16#13#,
       16#16# => 16#1F#, 16#17# => 16#14#, 16#18# => 16#16#,
       16#19# => 16#2F#, 16#1A# => 16#11#, 16#1B# => 16#2D#,
       16#1C# => 16#15#, 16#1D# => 16#2C#, 16#1E# => 16#02#,
       16#1F# => 16#03#, 16#20# => 16#04#, 16#21# => 16#05#,
       16#22# => 16#06#, 16#23# => 16#07#, 16#24# => 16#08#,
       16#25# => 16#09#, 16#26# => 16#0A#, 16#27# => 16#0B#,
       16#28# => 16#1C#, 16#29# => 16#01#, 16#2A# => 16#0E#,
       16#2B# => 16#0F#, 16#2C# => 16#39#, 16#2D# => 16#0C#,
       16#2E# => 16#0D#, 16#2F# => 16#1A#, 16#30# => 16#1B#,
       16#31# => 16#2B#, 16#32# => 16#2B#, 16#33# => 16#27#,
       16#34# => 16#28#, 16#35# => 16#29#, 16#36# => 16#33#,
       16#37# => 16#34#, 16#38# => 16#35#, 16#39# => 16#3A#,
       16#3A# => 16#3B#, 16#3B# => 16#3C#, 16#3C# => 16#3D#,
       16#3D# => 16#3E#, 16#3E# => 16#3F#, 16#3F# => 16#40#,
       16#40# => 16#41#, 16#41# => 16#42#, 16#42# => 16#43#,
       16#43# => 16#44#, 16#44# => 16#57#, 16#45# => 16#58#,
       16#46# => E0_Prefix + 16#37#, 16#47# => 16#46#,
       16#49# => E0_Prefix + 16#52#, 16#4A# => E0_Prefix + 16#47#,
       16#4B# => E0_Prefix + 16#49#, 16#4C# => E0_Prefix + 16#53#,
       16#4D# => E0_Prefix + 16#4F#, 16#4E# => E0_Prefix + 16#51#,
       16#4F# => E0_Prefix + 16#4D#, 16#50# => E0_Prefix + 16#4B#,
       16#51# => E0_Prefix + 16#50#, 16#52# => E0_Prefix + 16#48#,
       16#53# => 16#45#, 16#54# => E0_Prefix + 16#35#,
       16#55# => 16#37#, 16#56# => 16#4A#, 16#57# => 16#4E#,
       16#58# => E0_Prefix + 16#1C#, 16#59# => 16#4F#,
       16#5A# => 16#50#, 16#5B# => 16#51#, 16#5C# => 16#4B#,
       16#5D# => 16#4C#, 16#5E# => 16#4D#, 16#5F# => 16#47#,
       16#60# => 16#48#, 16#61# => 16#49#, 16#62# => 16#52#,
       16#63# => 16#53#, 16#64# => 16#56#,
       16#65# => E0_Prefix + 16#5D#, 16#66# => E0_Prefix + 16#5E#,
       16#67# => 16#59#, 16#68# => 16#64#, 16#69# => 16#65#,
       16#6A# => 16#66#, 16#6B# => 16#67#, 16#6C# => 16#68#,
       16#6D# => 16#69#, 16#6E# => 16#6A#, 16#6F# => 16#6B#,
       16#70# => 16#6C#, 16#71# => 16#6D#, 16#72# => 16#6E#,
       16#73# => 16#76#, 16#85# => 16#7E#, 16#87# => 16#73#,
       16#88# => 16#70#, 16#89# => 16#7D#, 16#8A# => 16#79#,
       16#8B# => 16#7B#, 16#8C# => 16#5C#, 16#90# => 16#F2#,
       16#91# => 16#F1#, 16#92# => 16#78#, 16#93# => 16#77#,
       16#94# => 16#76#, 16#E0# => 16#1D#, 16#E1# => 16#2A#,
       16#E2# => 16#38#, 16#E3# => E0_Prefix + 16#5B#,
       16#E4# => E0_Prefix + 16#1D#, 16#E5# => 16#36#,
       16#E6# => E0_Prefix + 16#38#, 16#E7# => E0_Prefix + 16#5C#,
       others => 0];

   --  The same for controls of the Generic Desktop and Consumer pages.
   type Control_Code is record
      Usage : Unsigned_32;
      Code  : Scancode;
   end record;
   Control_Codes : constant array (1 .. 21) of Control_Code :=
      [(16#0001_0081#, E0_Prefix + 16#5E#),
       (16#0001_0082#, E0_Prefix + 16#5F#),
       (16#0001_0083#, E0_Prefix + 16#63#),
       (16#000C_00B5#, E0_Prefix + 16#19#),
       (16#000C_00B6#, E0_Prefix + 16#10#),
       (16#000C_00B7#, E0_Prefix + 16#24#),
       (16#000C_00CD#, E0_Prefix + 16#22#),
       (16#000C_00E2#, E0_Prefix + 16#20#),
       (16#000C_00E9#, E0_Prefix + 16#30#),
       (16#000C_00EA#, E0_Prefix + 16#2E#),
       (16#000C_0183#, E0_Prefix + 16#6D#),
       (16#000C_018A#, E0_Prefix + 16#6C#),
       (16#000C_0192#, E0_Prefix + 16#21#),
       (16#000C_0194#, E0_Prefix + 16#6B#),
       (16#000C_0221#, E0_Prefix + 16#65#),
       (16#000C_0223#, E0_Prefix + 16#32#),
       (16#000C_0224#, E0_Prefix + 16#6A#),
       (16#000C_0225#, E0_Prefix + 16#69#),
       (16#000C_0226#, E0_Prefix + 16#68#),
       (16#000C_0227#, E0_Prefix + 16#67#),
       (16#000C_022A#, E0_Prefix + 16#66#)];

   --  USB keyboards leave repeating keys to the host. We will repeats the key
   --  pressed last, as PS/2 keyboards do, with their same delay and period,
   --  that is taken straight from Mr. Google.
   Repeat_Delay  : constant Time.Timestamp := (0, 500_000_000);
   Repeat_Period : constant Time.Timestamp := (0, 91_743_119);

   Callbacks : aliased HID_Callbacks := (others => System.Null_Address);

   procedure Register_Driver is
   begin
      Callbacks :=
         (Attach    => Attach'Address,
          Detach    => Detach'Address,
          Key       => Key'Address,
          Pointer   => Pointer'Address,
          Control   => Control'Address,
          others    => System.Null_Address);
      HID_Register (Callbacks, 0);
   end Register_Driver;

   procedure Init (Success : out Boolean) is
      Next      : HID_Group_Acc;
      Keyboards : Positive := 1;
      Mice      : Positive := 1;
   begin
      Success := True;
      loop
         Next := null;
         Synchronization.Seize (Groups_Mutex);
         for G of Groups loop
            if G /= null and then not G.Is_Registered and then
               G.Interfaces /= 0 and then
               (Next = null or else G.Location < Next.Location)
            then
               Next := G;
            end if;
         end loop;
         if Next /= null then
            Next.Is_Registered := True;
         end if;
         Synchronization.Release (Groups_Mutex);
         exit when Next = null;

         if Next.Has_Keyboard then
            declare
               Name : constant String := "usbkeyboard" & Keyboards'Image;
            begin
               Register
                  ((Data        => Next.Keyboard'Address,
                    Is_Block    => False,
                    Block_Size  => 4096,
                    Block_Count => 0,
                    Sync        => null,
                    Sync_Range  => null,
                    Read        => Read_Keyboard'Access,
                    Write       => null,
                    IO_Control  => null,
                    IO_Argument => null,
                    Mmap        => null,
                    Poll        => Poll_Keyboard'Access,
                    Remove      => null), Name, Success);
               exit when not Success;
               Keyboards := Keyboards + 1;
            end;
         end if;

         if Next.Has_Mouse then
            declare
               Name : constant String := "usbmouse" & Mice'Image;
            begin
               Register
                  ((Data        => Next.Mouse'Address,
                    Is_Block    => False,
                    Block_Size  => 4096,
                    Block_Count => 0,
                    Sync        => null,
                    Sync_Range  => null,
                    Read        => Read_Mouse'Access,
                    Write       => null,
                    IO_Control  => null,
                    IO_Argument => null,
                    Mmap        => null,
                    Poll        => Poll_Mouse'Access,
                    Remove      => null), Name, Success);
               exit when not Success;
               Mice := Mice + 1;
            end;
         end if;
      end loop;
   exception
      when Constraint_Error =>
         Success := False;
   end Init;

   procedure Put_Repeats is
      Now : Time.Timestamp;
   begin
      Arch.Clocks.Get_Monotonic_Time (Now);
      Synchronization.Seize (Groups_Mutex);
      for G of Groups loop
         if G /= null and then G.Repeat_Usage /= 0 and then
            Now >= G.Repeat_Next
         then
            Put_Make (G, G.Repeat_Code);
            G.Repeat_Next := Now + Repeat_Period;
         end if;
      end loop;
      Synchronization.Release (Groups_Mutex);
   exception
      when Constraint_Error =>
         Synchronization.Release (Groups_Mutex);
   end Put_Repeats;
   ----------------------------------------------------------------------------
   Keyboard : aliased Keyboard_Queue :=
      (Mutex => Synchronization.Unlocked_Semaphore,
       Data  => [others => 0],
       First => 1,
       Count => 0);
   Mouse : aliased Mouse_Queue :=
      (Mutex => Synchronization.Unlocked_Semaphore,
       Data  => [others => (X_Variation => 0,
                            Y_Variation => 0,
                            Z_Variation => 0,
                            X_Position  => 0,
                            Y_Position  => 0,
                            others      => False)],
       First => 1,
       Count => 0);

   procedure Put
      (Queue    : aliased in out Keyboard_Queue;
       Sequence : Operation_Data)
   is
   begin
      Synchronization.Seize (Queue.Mutex);
      if Queue.Count + Sequence'Length <= Keyboard_Length then
         for B of Sequence loop
            Queue.Data
               ((Queue.First + Queue.Count - 1) mod Keyboard_Length + 1) := B;
            Queue.Count := Queue.Count + 1;
         end loop;
      end if;
      Synchronization.Release (Queue.Mutex);
      Scheduler.Wake_Event (Queue'Address);
   exception
      when Constraint_Error =>
         Synchronization.Release (Queue.Mutex);
   end Put;

   procedure Put (Queue : aliased in out Mouse_Queue; Packet : Mouse_Data) is
      Last : Positive range 1 .. Mouse_Length;
      Is_Abs : Boolean;
   begin
      Synchronization.Seize (Queue.Mutex);
      if Queue.Count = Mouse_Length then
         Last := (Queue.First + Queue.Count - 2) mod Mouse_Length + 1;
         Is_Abs := Packet.Is_Absolute or Queue.Data (Last).Is_Absolute;
         Queue.Data (Last) :=
            (X_Variation     => Queue.Data (Last).X_Variation +
                                Packet.X_Variation,
             Y_Variation     => Queue.Data (Last).Y_Variation +
                                Packet.Y_Variation,
             Z_Variation     => Queue.Data (Last).Z_Variation +
                                Packet.Z_Variation,
             Is_Left_Click   => Packet.Is_Left_Click,
             Is_Right_Click  => Packet.Is_Right_Click,
             Is_Middle_Click => Packet.Is_Middle_Click,
             Is_4th_Button   => Packet.Is_4th_Button,
             Is_5th_Button   => Packet.Is_5th_Button,
             Is_Absolute     => Is_Abs,
             X_Position      => 0,
             Y_Position      => 0);
         if Is_Abs then
            Queue.Data (Last).X_Position := Packet.X_Position;
            Queue.Data (Last).Y_Position := Packet.Y_Position;
         end if;
      else
         Queue.Data ((Queue.First + Queue.Count - 1) mod Mouse_Length + 1) :=
            Packet;
         Queue.Count := Queue.Count + 1;
      end if;
      Synchronization.Release (Queue.Mutex);
      Scheduler.Wake_Event (Queue'Address);
   exception
      when Constraint_Error =>
         Synchronization.Release (Queue.Mutex);
   end Put;

   procedure Put_Bytes (Group : HID_Group_Acc; Bytes : Operation_Data) is
   begin
      if Group /= null and then Group.Is_Registered then
         Put (Group.Keyboard, Bytes);
      end if;
      Put (Keyboard, Bytes);
   end Put_Bytes;

   procedure Put_Make (Group : HID_Group_Acc; Code : Scancode) is
      Low : constant Unsigned_8 := Unsigned_8'Mod (Code);
   begin
      if (Code and E0_Prefix) /= 0 then
         Put_Bytes (Group, [16#E0#, Low]);
      else
         Put_Bytes (Group, [1 => Low]);
      end if;
   end Put_Make;

   procedure Put_Break (Group : HID_Group_Acc; Code : Scancode) is
      Low : constant Unsigned_8 := Unsigned_8'Mod (Code);
   begin
      if Low >= 16#80# then
         return;
      elsif (Code and E0_Prefix) /= 0 then
         Put_Bytes (Group, [16#E0#, Low or 16#80#]);
      else
         Put_Bytes (Group, [1 => Low or 16#80#]);
      end if;
   end Put_Break;

   procedure Press
      (Group      : HID_Group_Acc;
       Usage      : Unsigned_32;
       Code       : Scancode;
       Is_Pressed : Boolean)
   is
      Now : Time.Timestamp;
   begin
      if Code = 0 then
         return;
      elsif Is_Pressed then
         Put_Make (Group, Code);
         if Group /= null and (Code and 16#80#) = 0 then
            Arch.Clocks.Get_Monotonic_Time (Now);
            Group.Repeat_Usage := Usage;
            Group.Repeat_Code  := Code;
            Group.Repeat_Next  := Now + Repeat_Delay;
         end if;
      else
         Put_Break (Group, Code);
         if Group /= null and then Group.Repeat_Usage = Usage then
            Group.Repeat_Usage := 0;
         end if;
      end if;
   end Press;

   function Get_Group (Location : Unsigned_64) return HID_Group_Acc is
      Free : Natural := 0;
   begin
      for I in Groups'Range loop
         if Groups (I) /= null and then Groups (I).Location = Location then
            return Groups (I);
         elsif Free = 0 and then
            (Groups (I) = null or else
             (Groups (I).Interfaces = 0 and not Groups (I).Is_Registered))
         then
            Free := I;
         end if;
      end loop;

      if Free = 0 then
         return null;
      elsif Groups (Free) = null then
         Groups (Free) := new HID_Group'
            (Location      => Location,
             Device        => System.Null_Address,
             Interfaces    => 0,
             Has_Keyboard  => False,
             Has_Mouse     => False,
             Is_Registered => False,
             Keyboard      => <>,
             Mouse         => <>,
             Repeat_Usage  => 0,
             Repeat_Code   => 0,
             Repeat_Next   => (0, 0),
             Buttons       => 0,
             X_Position    => 0,
             Y_Position    => 0);
      else
         Groups (Free).Location     := Location;
         Groups (Free).Has_Keyboard := False;
         Groups (Free).Has_Mouse    := False;
         Groups (Free).Repeat_Usage := 0;
         Groups (Free).Buttons      := 0;
      end if;
      return Groups (Free);
   exception
      when Constraint_Error =>
         return null;
   end Get_Group;

   function Scale (Value, Min, Max : Integer_32) return Integer is
      Span, Pos : Integer_64;
   begin
      Span := Integer_64 (Max) - Integer_64 (Min);
      Pos  := Integer_64 (Value) - Integer_64 (Min);
      if Span <= 0 or Pos <= 0 then
         return 0;
      elsif Pos >= Span then
         return Max_Position;
      else
         return Integer (Pos * Max_Position / Span);
      end if;
   exception
      when Constraint_Error =>
         return 0;
   end Scale;
   ----------------------------------------------------------------------------
   procedure Attach (HID : System.Address) is
      Kinds       : constant Unsigned_32 := HID_Kinds (HID);
      Is_Keyboard : constant Boolean :=
         (Kinds and (TENDRIL_HID_KEYBOARD or TENDRIL_HID_CONSUMER or
                     TENDRIL_HID_SYSTEM)) /= 0;
      Is_Mouse    : constant Boolean :=
         (Kinds and (TENDRIL_HID_MOUSE or TENDRIL_HID_ABSOLUTE or
                     TENDRIL_HID_DIGITISER)) /= 0;
      Dev         : System.Address;
      Group       : HID_Group_Acc;
   begin
      if not Is_Keyboard and not Is_Mouse then
         return;
      end if;

      Dev := Interface_Device (HID_Interface (HID));
      Synchronization.Seize (Groups_Mutex);
      Group := Get_Group (Get_Location (Dev));
      if Group /= null then
         Group.Device     := Dev;
         Group.Interfaces := Group.Interfaces + 1;
         if not Group.Is_Registered then
            Group.Has_Keyboard := Group.Has_Keyboard or Is_Keyboard;
            Group.Has_Mouse    := Group.Has_Mouse    or Is_Mouse;
         end if;
         HID_Set_User (HID, C1.To_Address (C1.Object_Pointer (Group)));
      else
         HID_Set_User (HID, System.Null_Address);
      end if;
      Synchronization.Release (Groups_Mutex);
   exception
      when Constraint_Error =>
         Synchronization.Release (Groups_Mutex);
   end Attach;

   procedure Detach (HID : System.Address) is
      Group : constant HID_Group_Acc :=
         HID_Group_Acc (C1.To_Pointer (HID_User (HID)));
   begin
      if Group /= null then
         Synchronization.Seize (Groups_Mutex);
         Group.Interfaces := Group.Interfaces - 1;
         Synchronization.Release (Groups_Mutex);
      end if;
   exception
      when Constraint_Error =>
         Synchronization.Release (Groups_Mutex);
   end Detach;

   procedure Key
      (HID        : System.Address;
       Usage      : Unsigned_16;
       Is_Pressed : C_bool;
       Modifiers  : Unsigned_8)
   is
      Group : constant HID_Group_Acc :=
         HID_Group_Acc (C1.To_Pointer (HID_User (HID)));
      Control_Mask : constant := 16#11#;
   begin
      if Usage > Unsigned_16 (Key_Codes'Last) then
         return;
      end if;

      Synchronization.Seize (Groups_Mutex);
      if Usage = Pause_Usage then
         --  Pause sends its whole sequence when pressed, and with Control
         --  held, it is Break.
         if Is_Pressed then
            if (Modifiers and Control_Mask) /= 0 then
               Put_Bytes (Group, [16#E0#, 16#46#, 16#E0#, 16#C6#]);
            else
               Put_Bytes
                  (Group, [16#E1#, 16#1D#, 16#45#, 16#E1#, 16#9D#, 16#C5#]);
            end if;
            if Group /= null then
               Group.Repeat_Usage := 0;
            end if;
         end if;
      else
         Press (Group, 16#0007_0000# or Unsigned_32 (Usage),
                Key_Codes (Unsigned_8 (Usage)), Boolean (Is_Pressed));
      end if;
      Synchronization.Release (Groups_Mutex);
   exception
      when Constraint_Error =>
         Synchronization.Release (Groups_Mutex);
   end Key;

   procedure Pointer (HID : System.Address; Event : Pointer_Event) is
      Group  : constant HID_Group_Acc :=
         HID_Group_Acc (C1.To_Pointer (HID_User (HID)));
      Packet : Mouse_Data;
   begin
      Packet :=
         (X_Variation     => Integer (Event.DX),
          Y_Variation     => Integer (Event.DY),
          Z_Variation     => -Integer (Event.Wheel),
          Is_Left_Click   => (Event.Buttons and 2#00001#) /= 0,
          Is_Right_Click  => (Event.Buttons and 2#00010#) /= 0,
          Is_Middle_Click => (Event.Buttons and 2#00100#) /= 0,
          Is_4th_Button   => (Event.Buttons and 2#01000#) /= 0,
          Is_5th_Button   => (Event.Buttons and 2#10000#) /= 0,
          Is_Absolute     => Event.Is_Absolute,
          X_Position      => 0,
          Y_Position      => 0);
      if Event.Is_Absolute then
         Packet.X_Position := Scale (Event.X, Event.X_Min, Event.X_Max);
         Packet.Y_Position := Scale (Event.Y, Event.Y_Min, Event.Y_Max);
      end if;

      Synchronization.Seize (Groups_Mutex);
      if Group = null then
         Put (Mouse, Packet);
      elsif Event.DX /= 0 or Event.DY /= 0 or Event.Wheel /= 0 or
            Event.Buttons /= Group.Buttons or
            (Event.Is_Absolute and
             (Packet.X_Position /= Group.X_Position or
              Packet.Y_Position /= Group.Y_Position))
      then
         Group.Buttons := Event.Buttons;
         if Event.Is_Absolute then
            Group.X_Position := Packet.X_Position;
            Group.Y_Position := Packet.Y_Position;
         end if;
         if Group.Is_Registered then
            Put (Group.Mouse, Packet);
         end if;
         Put (Mouse, Packet);
      end if;
      Synchronization.Release (Groups_Mutex);
   exception
      when Constraint_Error =>
         Synchronization.Release (Groups_Mutex);
   end Pointer;

   procedure Control
      (HID        : System.Address;
       Usage      : Unsigned_32;
       Is_Pressed : C_bool)
   is
      Group : constant HID_Group_Acc :=
         HID_Group_Acc (C1.To_Pointer (HID_User (HID)));
   begin
      for C of Control_Codes loop
         if C.Usage = Usage then
            Synchronization.Seize (Groups_Mutex);
            Press (Group, Usage, C.Code, Boolean (Is_Pressed));
            Synchronization.Release (Groups_Mutex);
            return;
         end if;
      end loop;
   end Control;
   ----------------------------------------------------------------------------
   procedure Read_Keyboard
      (Key         : System.Address;
       Offset      : Unsigned_64;
       Data        : out Operation_Data;
       Ret_Count   : out Natural;
       Success     : out Dev_Status;
       Is_Blocking : Boolean)
   is
      pragma Unreferenced (Offset);
      Queue      : Keyboard_Queue with Import, Address => Key;
      Registered : Boolean;
      Is_Held    : Boolean := False;
   begin
      Data      := [others => 0];
      Ret_Count := 0;
      loop
         Devices.USB.Poll_Input;
         Scheduler.Begin_Wait;
         Scheduler.Add_Wait_Key (Key, Registered);
         Scheduler.Clear_Wake;
         Synchronization.Seize (Queue.Mutex);
         Is_Held := True;
         exit when Queue.Count /= 0 or not Is_Blocking or Data'Length = 0;
         Is_Held := False;
         Synchronization.Release (Queue.Mutex);

         if Scheduler.Is_Interrupted then
            Scheduler.End_Wait;
            Success := Dev_Interrupted;
            return;
         end if;
         Scheduler.Wait_Event
            (Scheduler.No_Deadline, Scheduler.Polled_Sleep_Micros);
         Scheduler.End_Wait;
      end loop;
      Scheduler.End_Wait;

      Ret_Count := Natural'Min (Queue.Count, Data'Length);
      for I in 1 .. Ret_Count loop
         Data (Data'First + I - 1) := Queue.Data (Queue.First);
         Queue.First := Queue.First mod Keyboard_Length + 1;
      end loop;
      Queue.Count := Queue.Count - Ret_Count;
      Is_Held := False;
      Synchronization.Release (Queue.Mutex);

      Success :=
         (if Ret_Count = 0 and Data'Length /= 0 then Dev_Would_Block
          else Dev_Success);
   exception
      when Constraint_Error =>
         if Is_Held then
            Synchronization.Release (Queue.Mutex);
         end if;
         Ret_Count := 0;
         Success   := Dev_IO_Failure;
   end Read_Keyboard;

   procedure Poll_Keyboard
      (Data      : System.Address;
       Can_Read  : out Boolean;
       Can_Write : out Boolean;
       Is_Error  : out Boolean)
   is
      Queue : Keyboard_Queue with Import, Address => Data;
   begin
      Devices.USB.Poll_Input;
      Synchronization.Seize (Queue.Mutex);
      Can_Read := Queue.Count /= 0;
      Synchronization.Release (Queue.Mutex);
      Can_Write := False;
      Is_Error  := False;
   end Poll_Keyboard;

   procedure Read_Mouse
      (Key         : System.Address;
       Offset      : Unsigned_64;
       Data        : out Operation_Data;
       Ret_Count   : out Natural;
       Success     : out Dev_Status;
       Is_Blocking : Boolean)
   is
      pragma Unreferenced (Offset);
      Queue      : Mouse_Queue with Import, Address => Key;
      Registered : Boolean;
      Is_Held    : Boolean := False;
      Size       : constant Natural := Mouse_Data'Size / 8;
   begin
      Data      := [others => 0];
      Ret_Count := 0;
      if Data'Length < Size then
         Success := Dev_IO_Failure;
         return;
      end if;

      loop
         Devices.USB.Poll_Input;
         Scheduler.Begin_Wait;
         Scheduler.Add_Wait_Key (Key, Registered);
         Scheduler.Clear_Wake;
         Synchronization.Seize (Queue.Mutex);
         Is_Held := True;
         exit when Queue.Count /= 0 or not Is_Blocking;
         Is_Held := False;
         Synchronization.Release (Queue.Mutex);

         if Scheduler.Is_Interrupted then
            Scheduler.End_Wait;
            Success := Dev_Interrupted;
            return;
         end if;
         Scheduler.Wait_Event
            (Scheduler.No_Deadline, Scheduler.Polled_Sleep_Micros);
         Scheduler.End_Wait;
      end loop;
      Scheduler.End_Wait;

      if Queue.Count /= 0 then
         declare
            Packet : constant Mouse_Data := Queue.Data (Queue.First);
            Bytes  : Operation_Data (1 .. Size)
               with Import, Address => Packet'Address;
         begin
            Data (Data'First .. Data'First + Size - 1) := Bytes;
            Queue.First := Queue.First mod Mouse_Length + 1;
            Queue.Count := Queue.Count - 1;
            Ret_Count   := Size;
            Success     := Dev_Success;
         end;
      else
         Success := Dev_Would_Block;
      end if;
      Is_Held := False;
      Synchronization.Release (Queue.Mutex);
   exception
      when Constraint_Error =>
         if Is_Held then
            Synchronization.Release (Queue.Mutex);
         end if;
         Ret_Count := 0;
         Success   := Dev_IO_Failure;
   end Read_Mouse;

   procedure Poll_Mouse
      (Data      : System.Address;
       Can_Read  : out Boolean;
       Can_Write : out Boolean;
       Is_Error  : out Boolean)
   is
      Queue : Mouse_Queue with Import, Address => Data;
   begin
      Devices.USB.Poll_Input;
      Synchronization.Seize (Queue.Mutex);
      Can_Read := Queue.Count /= 0;
      Synchronization.Release (Queue.Mutex);
      Can_Write := False;
      Is_Error  := False;
   end Poll_Mouse;
end Devices.USB.HID;
