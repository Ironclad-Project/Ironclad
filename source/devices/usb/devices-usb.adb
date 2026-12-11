--  devices-usb.adb: USB host controllers, driven by the Tendril library.
--  Copyright (C) 2026 Mintsuki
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

with System.Storage_Elements; use System.Storage_Elements;
with Ada.Unchecked_Deallocation;
with Interfaces.C.Strings;
with Alignment;
with Arch.Clocks;
with Arch.MMU;
with Arch.Snippets;
with Memory.MMU;
with Memory.Physical;
with Messages;
with Scheduler;
with Time; use Time;
with Devices.USB.HID;
with Devices.USB.Storage;

package body Devices.USB with SPARK_Mode => Off is
   use type System.Address;

   package A is new Alignment (Unsigned_64);

   procedure Free is new Ada.Unchecked_Deallocation
      (Controller, Controller_Acc);

   --  How long Init waits for the devices plugged in to be set up, which
   --  mass storage can take up to 15 seconds for.
   Boot_Timeout : constant Time.Timestamp := (20, 0);

   procedure Init (Success : out Boolean) is
      type Kind is record
         Prog_If : Unsigned_8;
         HC_Type : int;
      end record;

      --  EHCI controllers go before their companions, which would take
      --  their high-speed devices.
      #if ArchName = """x86_64-limine"""
         Kinds : constant array (1 .. 4) of Kind :=
            [(16#30#, TENDRIL_HC_XHCI),
             (16#20#, TENDRIL_HC_EHCI),
             (16#10#, TENDRIL_HC_OHCI),
             (16#00#, TENDRIL_HC_UHCI)];
      #else
         Kinds : constant array (1 .. 3) of Kind :=
            [(16#30#, TENDRIL_HC_XHCI),
             (16#20#, TENDRIL_HC_EHCI),
             (16#10#, TENDRIL_HC_OHCI)];
      #end if;

      Dev   : Devices.PCI.PCI_Device;
      Found : Boolean;
   begin
      Success := True;

      HID.Register_Driver;
      Storage.Register_Driver;

      for K of Kinds loop
         for Idx in 1 .. Devices.PCI.Enumerate_Devices (16#0C#, 16#03#,
                                                         K.Prog_If)
         loop
            Devices.PCI.Search_Device
               (16#0C#, 16#03#, K.Prog_If, Idx, Dev, Found);
            if Found then
               Add_Controller (Dev, K.HC_Type);
            end if;
         end loop;
      end loop;

      if (for all C of Controllers => C = null) then
         Is_Booting := False;
         return;
      end if;

      Wait_For_Boot_Devices;
      Is_Booting := False;

      HID.Init (Success);
      if Success then
         Storage.Init (Success);
      end if;
   exception
      when Constraint_Error =>
         Success := False;
   end Init;

   procedure Poll_Input is
   begin
      Poll_All;
      HID.Put_Repeats;
   end Poll_Input;

   procedure Poll_All is
   begin
      for C of Controllers loop
         if C /= null then
            Poll (C);
         end if;
      end loop;
   end Poll_All;

   procedure Poll (Ctrl : Controller_Acc) is
      Discard : Unsigned_64;
   begin
      Synchronization.Seize (Ctrl.Mutex);
      Discard := HC_Poll (Ctrl.HC);
      Synchronization.Release (Ctrl.Mutex);
   exception
      when Constraint_Error =>
         null;
   end Poll;

   function Get_Controller (Dev : System.Address) return Controller_Acc is
      HC : constant System.Address := Device_HC (Dev);
   begin
      for C of Controllers loop
         if C /= null and then C.HC = HC then
            return C;
         end if;
      end loop;
      return null;
   end Get_Controller;

   function Get_Location (Dev : System.Address) return Unsigned_64 is
      Ports : array (1 .. 7) of Unsigned_8 := [others => 0];
      Count : Natural := 0;
      Curr  : System.Address := Dev;
      Ctrl  : constant Controller_Acc := Get_Controller (Dev);
      Key   : Unsigned_64 := 0;
   begin
      while Curr /= System.Null_Address and Count < Ports'Length loop
         Ports (Ports'Last - Count) := Device_Port (Curr);
         Count := Count + 1;
         Curr  := Device_Parent (Curr);
      end loop;

      for I in 1 .. Max_Controllers loop
         if Controllers (I) = Ctrl then
            Key := Shift_Left (Unsigned_64 (I), 56);
         end if;
      end loop;
      for I in 1 .. Count loop
         Key := Key or Shift_Left
            (Unsigned_64 (Ports (Ports'Last - Count + I)), 56 - 8 * I);
      end loop;
      return Key;
   exception
      when Constraint_Error =>
         return 0;
   end Get_Location;

   procedure Complete (Ctx : System.Address; Status : int) is
      Done : Completion with Import, Address => Ctx;
   begin
      Done.Status  := Status;
      Done.Is_Done := True;
   end Complete;

   procedure Wait (Ctrl : Controller_Acc; Done : Completion) is
   begin
      loop
         Poll (Ctrl);
         exit when Done.Is_Done;
         Scheduler.Yield_If_Able;
      end loop;
   end Wait;

   procedure Add_Controller (Dev : Devices.PCI.PCI_Device; HC_Type : int) is
      BAR      : Devices.PCI.Base_Address_Register;
      Ctrl     : Controller_Acc;
      Start    : Unsigned_64;
      Length   : Unsigned_64;
      Status   : int;
      Success  : Boolean;
   begin
      Devices.PCI.Get_BAR
         (Dev, (if HC_Type = TENDRIL_HC_UHCI then 4 else 0), BAR, Success);
      if not Success or BAR.Size = 0 then
         Put_Line ("usb: ", HC_Type_Str (HC_Type),
                   " controller without registers");
         return;
      end if;

      Ctrl := new Controller'
         (HC      => System.Null_Address,
          PCI_Dev => Dev,
          Is_PIO  => not BAR.Is_MMIO,
          Base    => Unsigned_64 (BAR.Base),
          Mutex   => Synchronization.Unlocked_Mutex);

      if BAR.Is_MMIO then
         Start  := A.Align_Down (Unsigned_64 (BAR.Base), Memory.MMU.Page_Size);
         Length := A.Align_Up (Unsigned_64 (BAR.Base) + BAR.Size,
                               Memory.MMU.Page_Size) - Start;
         Memory.MMU.Map_Range
            (Map            => Memory.MMU.Kernel_Table,
             Physical_Start => To_Address (Integer_Address (Start)),
             Virtual_Start  => To_Address
               (Integer_Address (Start) + Memory.Memory_Offset),
             Length         => Storage_Count (Length),
             Permissions    =>
               (Is_User_Accessible => False,
                Can_Read           => True,
                Can_Write          => True,
                Can_Execute        => False,
                Is_Global          => True),
             Success        => Success,
             Caching        => Arch.MMU.Uncacheable);
         if not Success then
            Put_Line ("usb: could not map the registers of an ",
                      HC_Type_Str (HC_Type), " controller");
            Free (Ctrl);
            return;
         end if;
         Ctrl.Base := Ctrl.Base + Memory.Memory_Offset;
      end if;

      Status := HC_Add
         ((HC_Type   => HC_Type,
           Ctx       => Ctrl.all'Address,
           Is_PCI    => True,
           Has_IRQ   => False,
           Quirks    => 0,
           Regs_Size => size_t (BAR.Size)),
          Ctrl.HC);
      if Status /= TENDRIL_OK then
         Put_Line ("usb: could not start a controller, ", Status_Str (Status));
         Free (Ctrl);
         return;
      end if;

      for C of Controllers loop
         if C = null then
            C := Ctrl;
            return;
         end if;
      end loop;

      --  Only reached with more controllers than there is room for, in which
      --  case the controller is left running but never polled.
      Messages.Put_Line ("usb: too many controllers, ignoring one");
   exception
      when Constraint_Error =>
         Messages.Put_Line ("usb: exception adding a controller");
   end Add_Controller;

   procedure Wait_For_Boot_Devices is
      Final, Now : Time.Timestamp;
      Are_Ready  : Boolean;
      Discard    : Unsigned_64;
   begin
      Arch.Clocks.Get_Monotonic_Time (Final);
      Final := Final + Boot_Timeout;
      loop
         Are_Ready := True;
         for C of Controllers loop
            if C /= null then
               Synchronization.Seize (C.Mutex);
               Discard   := HC_Poll (C.HC);
               Are_Ready := Boolean (HC_Ready (C.HC)) and Are_Ready;
               Synchronization.Release (C.Mutex);
            end if;
         end loop;
         exit when Are_Ready;

         Arch.Clocks.Get_Monotonic_Time (Now);
         if Now >= Final then
            Messages.Put_Line ("usb: gave up waiting for some devices");
            exit;
         end if;
         Arch.Snippets.Pause;
      end loop;
   exception
      when Constraint_Error =>
         Messages.Put_Line ("usb: exception waiting for devices");
   end Wait_For_Boot_Devices;

   procedure Put_Line
      (Message  : String;
       C_String : System.Address;
       Suffix   : String := "")
   is
      Str : String (1 .. Interfaces.C.Strings.Strlen (C_String))
         with Import, Address => C_String;
   begin
      Messages.Put_Line (Message & Str & Suffix);
   exception
      when Constraint_Error =>
         null;
   end Put_Line;
   ----------------------------------------------------------------------------
   function Glue_Alloc (Size : size_t) return System.Address is
      Addr    : Memory.Virtual_Address;
      Success : Boolean;
   begin
      Memory.Physical.User_Alloc (Addr, Unsigned_64 (Size), Success);
      return (if Success then To_Address (Addr) else System.Null_Address);
   end Glue_Alloc;

   procedure Glue_Free (Ptr : System.Address; Size : size_t) is
      pragma Unreferenced (Size);
   begin
      Memory.Physical.Free (size_t (To_Integer (Ptr)));
   end Glue_Free;

   function Glue_DMA_Alloc
      (Ctx   : System.Address;
       Size  : size_t;
       Align : size_t;
       DMA32 : C_bool;
       DMA   : out Unsigned_64) return System.Address
   is
      pragma Unreferenced (Ctx);
      Block_Align : constant Unsigned_64 :=
         Unsigned_64'Max (Unsigned_64 (Align), Memory.MMU.Page_Size);
      Block   : Memory.Virtual_Address;
      Result  : Unsigned_64;
      Success : Boolean;
   begin
      DMA := 0;
      if DMA32 then
         Memory.Physical.Lower_Half_Alloc
            (Block, Unsigned_64 (Size) + Block_Align, Success);
      else
         Memory.Physical.User_Alloc
            (Block, Unsigned_64 (Size) + Block_Align, Success);
      end if;
      if not Success then
         return System.Null_Address;
      end if;

      Result := A.Align_Up (Unsigned_64 (Block) + 1, Block_Align);
      declare
         Start : Memory.Virtual_Address
            with Import, Address => To_Address (Integer_Address (Result - 8));
      begin
         Start := Block;
      end;
      DMA := Result - Memory.Memory_Offset;
      return To_Address (Integer_Address (Result));
   end Glue_DMA_Alloc;

   procedure Glue_DMA_Free
      (Ctx  : System.Address;
       Ptr  : System.Address;
       Size : size_t)
   is
      pragma Unreferenced (Ctx, Size);
      Start : Memory.Virtual_Address with Import, Address => Ptr - 8;
   begin
      Memory.Physical.Free (size_t (Start));
   end Glue_DMA_Free;

   function Glue_DMA_Map
      (Ctx  : System.Address;
       Ptr  : System.Address;
       Size : size_t;
       Dir  : int;
       DMA  : out Unsigned_64) return size_t
   is
      pragma Unreferenced (Ctx, Dir);
      Addr : constant Integer_Address := To_Integer (Ptr);
   begin
      if Addr >= Memory.Memory_Offset and then
         Addr < Memory.Kernel_Offset and then
         Integer_Address (Size) <= Memory.Kernel_Offset - Addr
      then
         DMA := Unsigned_64 (Addr - Memory.Memory_Offset);
         return Size;
      else
         DMA := 0;
         return 0;
      end if;
   end Glue_DMA_Map;

   procedure Glue_DMA_Unmap
      (Ctx  : System.Address;
       Ptr  : System.Address;
       Size : size_t;
       Dir  : int;
       DMA  : Unsigned_64)
   is
      pragma Unreferenced (Ctx, Ptr, Size, Dir, DMA);
   begin
      null;
   end Glue_DMA_Unmap;

   procedure Glue_DMA_Barrier is
   begin
      Arch.Snippets.Full_Memory_Load_Store_Barrier;
   end Glue_DMA_Barrier;

   function Glue_Read8 (Ctx : System.Address; Offset : Unsigned_32)
      return Unsigned_8
   is
      Ctrl   : Controller with Import, Address => Ctx;
      Result : Unsigned_8;
   begin
      #if ArchName = """x86_64-limine"""
         if Ctrl.Is_PIO then
            return Arch.Snippets.Port_In
               (Unsigned_16'Mod (Ctrl.Base + Unsigned_64 (Offset)));
         end if;
      #end if;
      declare
         Reg : Unsigned_8 with Import, Volatile, Address => To_Address
            (Integer_Address (Ctrl.Base + Unsigned_64 (Offset)));
      begin
         Result := Reg;
      end;
      Arch.Snippets.Full_Memory_Load_Store_Barrier;
      return Result;
   end Glue_Read8;

   function Glue_Read16 (Ctx : System.Address; Offset : Unsigned_32)
      return Unsigned_16
   is
      Ctrl   : Controller with Import, Address => Ctx;
      Result : Unsigned_16;
   begin
      #if ArchName = """x86_64-limine"""
         if Ctrl.Is_PIO then
            return Arch.Snippets.Port_In16
               (Unsigned_16'Mod (Ctrl.Base + Unsigned_64 (Offset)));
         end if;
      #end if;
      declare
         Reg : Unsigned_16 with Import, Volatile, Address => To_Address
            (Integer_Address (Ctrl.Base + Unsigned_64 (Offset)));
      begin
         Result := Reg;
      end;
      Arch.Snippets.Full_Memory_Load_Store_Barrier;
      return Result;
   end Glue_Read16;

   function Glue_Read32 (Ctx : System.Address; Offset : Unsigned_32)
      return Unsigned_32
   is
      Ctrl   : Controller with Import, Address => Ctx;
      Result : Unsigned_32;
   begin
      #if ArchName = """x86_64-limine"""
         if Ctrl.Is_PIO then
            return Arch.Snippets.Port_In32
               (Unsigned_16'Mod (Ctrl.Base + Unsigned_64 (Offset)));
         end if;
      #end if;
      declare
         Reg : Unsigned_32 with Import, Volatile, Address => To_Address
            (Integer_Address (Ctrl.Base + Unsigned_64 (Offset)));
      begin
         Result := Reg;
      end;
      Arch.Snippets.Full_Memory_Load_Store_Barrier;
      return Result;
   end Glue_Read32;

   procedure Glue_Write8
      (Ctx    : System.Address;
       Offset : Unsigned_32;
       Value  : Unsigned_8)
   is
      Ctrl : Controller with Import, Address => Ctx;
   begin
      Arch.Snippets.Full_Memory_Load_Store_Barrier;
      #if ArchName = """x86_64-limine"""
         if Ctrl.Is_PIO then
            Arch.Snippets.Port_Out
               (Unsigned_16'Mod (Ctrl.Base + Unsigned_64 (Offset)),
                Value);
            return;
         end if;
      #end if;
      declare
         Reg : Unsigned_8 with Import, Volatile, Address => To_Address
            (Integer_Address (Ctrl.Base + Unsigned_64 (Offset)));
      begin
         Reg := Value;
      end;
   end Glue_Write8;

   procedure Glue_Write16
      (Ctx    : System.Address;
       Offset : Unsigned_32;
       Value  : Unsigned_16)
   is
      Ctrl : Controller with Import, Address => Ctx;
   begin
      Arch.Snippets.Full_Memory_Load_Store_Barrier;
      #if ArchName = """x86_64-limine"""
         if Ctrl.Is_PIO then
            Arch.Snippets.Port_Out16
               (Unsigned_16'Mod (Ctrl.Base + Unsigned_64 (Offset)),
                Value);
            return;
         end if;
      #end if;
      declare
         Reg : Unsigned_16 with Import, Volatile, Address => To_Address
            (Integer_Address (Ctrl.Base + Unsigned_64 (Offset)));
      begin
         Reg := Value;
      end;
   end Glue_Write16;

   procedure Glue_Write32
      (Ctx    : System.Address;
       Offset : Unsigned_32;
       Value  : Unsigned_32)
   is
      Ctrl : Controller with Import, Address => Ctx;
   begin
      Arch.Snippets.Full_Memory_Load_Store_Barrier;
      #if ArchName = """x86_64-limine"""
         if Ctrl.Is_PIO then
            Arch.Snippets.Port_Out32
               (Unsigned_16'Mod (Ctrl.Base + Unsigned_64 (Offset)),
                Value);
            return;
         end if;
      #end if;
      declare
         Reg : Unsigned_32 with Import, Volatile, Address => To_Address
            (Integer_Address (Ctrl.Base + Unsigned_64 (Offset)));
      begin
         Reg := Value;
      end;
   end Glue_Write32;

   function Glue_PCI_Read8 (Ctx : System.Address; Offset : Unsigned_16)
      return Unsigned_8
   is
      Ctrl   : Controller with Import, Address => Ctx;
      Result : Unsigned_8;
   begin
      Devices.PCI.Read8 (Ctrl.PCI_Dev, Offset, Result);
      return Result;
   end Glue_PCI_Read8;

   function Glue_PCI_Read16 (Ctx : System.Address; Offset : Unsigned_16)
      return Unsigned_16
   is
      Ctrl   : Controller with Import, Address => Ctx;
      Result : Unsigned_16;
   begin
      Devices.PCI.Read16 (Ctrl.PCI_Dev, Offset, Result);
      return Result;
   end Glue_PCI_Read16;

   function Glue_PCI_Read32 (Ctx : System.Address; Offset : Unsigned_16)
      return Unsigned_32
   is
      Ctrl   : Controller with Import, Address => Ctx;
      Result : Unsigned_32;
   begin
      Devices.PCI.Read32 (Ctrl.PCI_Dev, Offset, Result);
      return Result;
   end Glue_PCI_Read32;

   procedure Glue_PCI_Write8
      (Ctx    : System.Address;
       Offset : Unsigned_16;
       Value  : Unsigned_8)
   is
      Ctrl : Controller with Import, Address => Ctx;
   begin
      Devices.PCI.Write8 (Ctrl.PCI_Dev, Offset, Value);
   end Glue_PCI_Write8;

   procedure Glue_PCI_Write16
      (Ctx    : System.Address;
       Offset : Unsigned_16;
       Value  : Unsigned_16)
   is
      Ctrl : Controller with Import, Address => Ctx;
   begin
      Devices.PCI.Write16 (Ctrl.PCI_Dev, Offset, Value);
   end Glue_PCI_Write16;

   procedure Glue_PCI_Write32
      (Ctx    : System.Address;
       Offset : Unsigned_16;
       Value  : Unsigned_32)
   is
      Ctrl : Controller with Import, Address => Ctx;
   begin
      Devices.PCI.Write32 (Ctrl.PCI_Dev, Offset, Value);
   end Glue_PCI_Write32;

   function Glue_PCI_Find_Read8
      (Ctx    : System.Address;
       Vendor : Unsigned_16;
       Device : Unsigned_16;
       Offset : Unsigned_16;
       Value  : out Unsigned_8) return C_bool
   is
      pragma Unreferenced (Ctx);
      Dev   : Devices.PCI.PCI_Device;
      Found : Boolean;
   begin
      Devices.PCI.Search_Device (Vendor, Device, 1, Dev, Found);
      if Found then
         Devices.PCI.Read8 (Dev, Offset, Value);
      else
         Value := 0;
      end if;
      return C_bool (Found);
   end Glue_PCI_Find_Read8;

   function Glue_Time_NS return Unsigned_64 is
      Now : Time.Timestamp;
   begin
      Arch.Clocks.Get_Monotonic_Time (Now);
      return Time.To_Nanoseconds (Now);
   end Glue_Time_NS;

   procedure Glue_Lock (Ctx : System.Address) is
      pragma Unreferenced (Ctx);
   begin
      null;
   end Glue_Lock;

   procedure Glue_Unlock (Ctx : System.Address) is
      pragma Unreferenced (Ctx);
   begin
      null;
   end Glue_Unlock;

   procedure Glue_Log (Level : int; Message : System.Address) is
      pragma Unreferenced (Level);
   begin
      Put_Line ("usb: ", Message);
   end Glue_Log;
end Devices.USB;
