--  devices-usb-storage.adb: USB mass storage.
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

with System.Address_To_Access_Conversions;
with Messages;

package body Devices.USB.Storage with SPARK_Mode => Off is
   use type System.Address;

   package C1 is new System.Address_To_Access_Conversions (Disk);

   Callbacks : aliased MSC_Callbacks := (others => System.Null_Address);

   procedure Register_Driver is
   begin
      Callbacks :=
         (Attach         => Attach'Address,
          Detach         => Detach'Address,
          Medium_Changed => System.Null_Address);
      MSC_Register (Callbacks);
   end Register_Driver;

   procedure Init (Success : out Boolean) is
      Next  : Disk_Acc;
      Index : Positive := 1;
   begin
      Success := True;
      loop
         Next := null;
         for D of Disks loop
            if D /= null and then D.Name = null and then
               D.LUN /= System.Null_Address and then
               (Next = null or else D.Location < Next.Location or else
                (D.Location = Next.Location and
                 D.LUN_Number < Next.LUN_Number))
            then
               Next := D;
            end if;
         end loop;
         exit when Next = null;

         Register_Disk (Next, Index, Success);
         exit when not Success;
         Index := Index + 1;
      end loop;
   exception
      when Constraint_Error =>
         Success := False;
   end Init;
   ----------------------------------------------------------------------------
   procedure Register_Disk
      (D       : Disk_Acc;
       Index   : Positive;
       Success : out Boolean)
   is
   begin
      D.Name   := new String'("usbdisk" & Index'Image);
      D.Cache  := new Caching.Cache_Registry;
      D.Buffer := new Read_Ahead_Data;
      Caching.Init
         (C1.To_Address (C1.Object_Pointer (D)),
          D.Block_Count * Unsigned_64 (D.Block_Size / 512),
          Read_Sector'Access,
          Write_Sector'Access,
          D.Cache.all);

      Register
         ((Data        => C1.To_Address (C1.Object_Pointer (D)),
           Is_Block    => True,
           Block_Size  => D.Block_Size,
           Block_Count => D.Block_Count,
           Read        => Read'Access,
           Write       => (if D.Is_Read_Only then null else Write'Access),
           Sync        => Sync'Access,
           Sync_Range  => Sync_Range'Access,
           IO_Control  => IO_Control'Access,
           IO_Argument => IO_Argument'Access,
           Mmap        => null,
           Poll        => null,
           Remove      => null), D.Name.all, Success);
      if Success then
         Put_Line ("usb: " & D.Name.all & " is ", MSC_Product (D.LUN));
         Partitions.Parse_Partitions
            (D.Name.all, Fetch (D.Name.all), D.Parts, Success);
      end if;
   exception
      when Constraint_Error =>
         Success := False;
   end Register_Disk;

   function Transfer
      (D      : Disk_Acc;
       Op     : int;
       LBA    : Unsigned_64;
       Count  : Unsigned_64;
       Buffer : System.Address) return Boolean
   is
      Done    : aliased Completion := (Is_Done => False, Status => 0);
      Request : aliased MSC_Request :=
         (Op       => Op,
          LBA      => LBA,
          Count    => size_t (Count),
          Buffer   => Buffer,
          Done     => Request_Done'Address,
          Context  => Done'Address,
          Status   => TENDRIL_OK,
          Internal => <>);
      Status : int := TENDRIL_ERR_NO_DEVICE;
   begin
      Synchronization.Seize (D.Ctrl.Mutex);
      if D.LUN /= System.Null_Address then
         Status := MSC_Submit (D.LUN, Request);
      end if;
      Synchronization.Release (D.Ctrl.Mutex);
      if Status /= TENDRIL_OK then
         return False;
      end if;

      Wait (D.Ctrl, Done);
      return Done.Status = TENDRIL_OK;
   exception
      when Constraint_Error =>
         return False;
   end Transfer;

   procedure Fill_Buffer
      (D       : Disk_Acc;
       LBA     : Unsigned_64;
       Success : out Boolean)
   is
      Count : Unsigned_64;
   begin
      Count := Unsigned_64'Min
         (Read_Ahead_Size / Unsigned_64 (D.Block_Size), D.Block_Count - LBA);
      D.Buffer_Count := 0;
      Success := Transfer
         (D, TENDRIL_MSC_READ, LBA, Count, D.Buffer.all'Address);
      if Success then
         D.Buffer_LBA   := LBA;
         D.Buffer_Count := Count;
      end if;
   exception
      when Constraint_Error =>
         Success := False;
   end Fill_Buffer;

   procedure Read_Sector
      (Drive       : System.Address;
       LBA         : Unsigned_64;
       Data_Buffer : out Caching.Sector_Data;
       Success     : out Boolean)
   is
      D       : constant Disk_Acc := Disk_Acc (C1.To_Pointer (Drive));
      Sectors : Unsigned_64;
      Block   : Unsigned_64;
      Offset  : Natural;
      Is_Held : Boolean := False;
   begin
      Sectors := Unsigned_64 (D.Block_Size / 512);
      Block   := LBA / Sectors;
      Synchronization.Seize (D.Mutex);
      Is_Held := True;
      if Block >= D.Buffer_LBA and then
         Block - D.Buffer_LBA < D.Buffer_Count
      then
         Success := True;
      else
         Fill_Buffer (D, Block, Success);
      end if;
      if Success then
         Offset := Natural (Block - D.Buffer_LBA) * D.Block_Size +
                   Natural (LBA mod Sectors) * 512;
         Data_Buffer := D.Buffer (Offset + 1 .. Offset + 512);
      else
         Data_Buffer := [others => 0];
      end if;
      Synchronization.Release (D.Mutex);
   exception
      when Constraint_Error =>
         if Is_Held then
            Synchronization.Release (D.Mutex);
         end if;
         Data_Buffer := [others => 0];
         Success     := False;
   end Read_Sector;

   procedure Write_Sector
      (Drive       : System.Address;
       LBA         : Unsigned_64;
       Data_Buffer : Caching.Sector_Data;
       Success     : out Boolean)
   is
      D       : constant Disk_Acc := Disk_Acc (C1.To_Pointer (Drive));
      Sectors : Unsigned_64;
      Block   : Unsigned_64;
      Offset  : Natural;
      Is_Held : Boolean := False;
   begin
      Sectors := Unsigned_64 (D.Block_Size / 512);
      Block   := LBA / Sectors;
      Synchronization.Seize (D.Mutex);
      Is_Held := True;
      Success := True;
      if Sectors /= 1 and not
         (Block >= D.Buffer_LBA and then Block - D.Buffer_LBA < D.Buffer_Count)
      then
         Fill_Buffer (D, Block, Success);
      end if;

      if not Success then
         null;
      elsif Block >= D.Buffer_LBA and then
            Block - D.Buffer_LBA < D.Buffer_Count
      then
         Offset := Natural (Block - D.Buffer_LBA) * D.Block_Size;
         D.Buffer (Offset + Natural (LBA mod Sectors) * 512 + 1 ..
                   Offset + Natural (LBA mod Sectors) * 512 + 512) :=
            Data_Buffer;
         Success := Transfer
            (D, TENDRIL_MSC_WRITE, Block, 1, D.Buffer (Offset + 1)'Address);
         if not Success then
            D.Buffer_Count := 0;
         end if;
      else
         Success := Transfer
            (D, TENDRIL_MSC_WRITE, Block, 1, Data_Buffer'Address);
      end if;
      Synchronization.Release (D.Mutex);
   exception
      when Constraint_Error =>
         if Is_Held then
            D.Buffer_Count := 0;
            Synchronization.Release (D.Mutex);
         end if;
         Success := False;
   end Write_Sector;

   procedure Read
      (Key         : System.Address;
       Offset      : Unsigned_64;
       Data        : out Operation_Data;
       Ret_Count   : out Natural;
       Success     : out Dev_Status;
       Is_Blocking : Boolean)
   is
      pragma Unreferenced (Is_Blocking);
   begin
      Caching.Read
         (Registry  => Disk_Acc (C1.To_Pointer (Key)).Cache.all,
          Offset    => Offset,
          Data      => Data,
          Ret_Count => Ret_Count,
          Success   => Success);
   exception
      when Constraint_Error =>
         Data      := [others => 0];
         Ret_Count := 0;
         Success   := Dev_IO_Failure;
   end Read;

   procedure Write
      (Key         : System.Address;
       Offset      : Unsigned_64;
       Data        : Operation_Data;
       Ret_Count   : out Natural;
       Success     : out Dev_Status;
       Is_Blocking : Boolean)
   is
      pragma Unreferenced (Is_Blocking);
   begin
      Caching.Write
         (Registry  => Disk_Acc (C1.To_Pointer (Key)).Cache.all,
          Offset    => Offset,
          Data      => Data,
          Ret_Count => Ret_Count,
          Success   => Success);
   exception
      when Constraint_Error =>
         Ret_Count := 0;
         Success   := Dev_IO_Failure;
   end Write;

   procedure Sync (Key : System.Address; Success : out Boolean) is
      D : constant Disk_Acc := Disk_Acc (C1.To_Pointer (Key));
   begin
      Caching.Sync (D.Cache.all, Success);
      if Success and not D.Is_Read_Only then
         Synchronization.Seize (D.Mutex);
         Success := Transfer
            (D, TENDRIL_MSC_FLUSH, 0, 0, System.Null_Address);
         Synchronization.Release (D.Mutex);
      end if;
   exception
      when Constraint_Error =>
         Success := False;
   end Sync;

   procedure Sync_Range
      (Key     : System.Address;
       Offset  : Unsigned_64;
       Count   : Unsigned_64;
       Success : out Boolean)
   is
      D : constant Disk_Acc := Disk_Acc (C1.To_Pointer (Key));
   begin
      Caching.Sync_Range (D.Cache.all, Offset, Count, Success);
      if Success and not D.Is_Read_Only then
         Synchronization.Seize (D.Mutex);
         Success := Transfer
            (D, TENDRIL_MSC_FLUSH, 0, 0, System.Null_Address);
         Synchronization.Release (D.Mutex);
      end if;
   exception
      when Constraint_Error =>
         Success := False;
   end Sync_Range;

   BLKRRPART : constant := 16#9825#;

   procedure IO_Control
      (Key      : System.Address;
       Request  : Unsigned_64;
       Argument : System.Address;
       Extra    : out Unsigned_64;
       Success  : out Boolean)
   is
      pragma Unreferenced (Argument);
      D : constant Disk_Acc := Disk_Acc (C1.To_Pointer (Key));
   begin
      Extra := 0;
      if Request = BLKRRPART then
         for Part of D.Parts loop
            exit when Part = Devices.Error_Handle;
            Devices.Remove (Part, Success);
            if not Success then
               return;
            end if;
         end loop;
         Partitions.Parse_Partitions
            (D.Name.all, Fetch (D.Name.all), D.Parts, Success);
      else
         Success := False;
      end if;
   exception
      when Constraint_Error =>
         Success := False;
   end IO_Control;

   procedure IO_Argument
      (Key     : System.Address;
       Request : Unsigned_64;
       Usage   : out IO_Usage;
       Size    : out Natural)
   is
      pragma Unreferenced (Key);
   begin
      Usage := (if Request = BLKRRPART then IO_No_Memory else IO_Unknown);
      Size  := 0;
   end IO_Argument;
   ----------------------------------------------------------------------------
   procedure Attach (LUN : System.Address) is
      Dev        : constant System.Address := MSC_Device (LUN);
      Location   : constant Unsigned_64    := Get_Location (Dev);
      LUN_Number : constant unsigned       := MSC_LUN_Number (LUN);
      Block_Size : constant size_t         := MSC_Block_Size (LUN);
      Blocks     : constant Unsigned_64    := MSC_Blocks (LUN);
   begin
      if not Boolean (MSC_Present (LUN)) or Blocks = 0 or
         Block_Size not in 512 | 1024 | 2048 | 4096
      then
         return;
      end if;

      for D of Disks loop
         if D /= null and then D.LUN = System.Null_Address and then
            D.Name /= null and then D.Location = Location and then
            D.LUN_Number = LUN_Number and then
            D.Block_Size = Natural (Block_Size) and then
            D.Block_Count = Blocks
         then
            D.LUN := LUN;
            Messages.Put_Line ("usb: " & D.Name.all & " is back");
            return;
         end if;
      end loop;

      if not Is_Booting or MSC_Type (LUN) not in 16#00# | 16#05# | 16#07# |
                                                  16#0E#
      then
         return;
      end if;

      for D of Disks loop
         if D = null then
            D := new Disk'
               (LUN          => LUN,
                Ctrl         => Get_Controller (Dev),
                Location     => Location,
                LUN_Number   => LUN_Number,
                Block_Size   => Natural (Block_Size),
                Block_Count  => Blocks,
                Is_Read_Only => Boolean (MSC_Write_Protected (LUN)),
                Mutex        => Synchronization.Unlocked_Mutex,
                Buffer       => null,
                Buffer_LBA   => 0,
                Buffer_Count => 0,
                Cache        => null,
                Parts        => <>,
                Name         => null);
            return;
         end if;
      end loop;
   exception
      when Constraint_Error =>
         null;
   end Attach;

   procedure Detach (LUN : System.Address) is
   begin
      for D of Disks loop
         if D /= null and then D.LUN = LUN then
            D.LUN := System.Null_Address;
         end if;
      end loop;
   exception
      when Constraint_Error =>
         null;
   end Detach;

   procedure Request_Done (Request : MSC_Request) is
   begin
      Complete (Request.Context, Request.Status);
   end Request_Done;
end Devices.USB.Storage;
