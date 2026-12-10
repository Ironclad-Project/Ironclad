--  devices-usb-storage.ads: USB mass storage.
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

with Devices.Drive_Cache;
with Devices.Partitions;

package Devices.USB.Storage with SPARK_Mode => Off is
   --  Register the class driver, before any controller is added.
   procedure Register_Driver;

   --  Register the disks found while booting, in the order of where they
   --  are plugged.
   procedure Init (Success : out Boolean);

private

   package Caching is new Devices.Drive_Cache (Sector_Size => 512);
   type Cache_Acc is access Caching.Cache_Registry;

   --  Every command costs a lot more than the blocks it moves, so reads take
   --  as many blocks as fit in a buffer, kept for the reads after them.
   Read_Ahead_Size : constant := 65536;
   subtype Read_Ahead_Data is Operation_Data (1 .. Read_Ahead_Size);
   type Read_Ahead_Acc is access Read_Ahead_Data;

   --  A logical unit, which is gone if LUN is null, and is waiting to be
   --  registered if Name is null.
   type String_Acc is access String;
   type Disk is record
      LUN          : System.Address;
      Ctrl         : Controller_Acc;
      Location     : Unsigned_64;
      LUN_Number   : unsigned;
      Block_Size   : Natural;
      Block_Count  : Unsigned_64;
      Is_Read_Only : Boolean;
      Mutex        : aliased Synchronization.Mutex;
      Buffer       : Read_Ahead_Acc;
      Buffer_LBA   : Unsigned_64;
      Buffer_Count : Unsigned_64;
      Cache        : Cache_Acc;
      Parts        : Partitions.Partition_Arr;
      Name         : String_Acc;
   end record;
   type Disk_Acc is access all Disk;

   Max_Disks : constant := 16;
   Disks : array (1 .. Max_Disks) of Disk_Acc := [others => null];

   procedure Register_Disk
      (D       : Disk_Acc;
       Index   : Positive;
       Success : out Boolean);

   function Transfer
      (D      : Disk_Acc;
       Op     : int;
       LBA    : Unsigned_64;
       Count  : Unsigned_64;
       Buffer : System.Address) return Boolean;

   procedure Fill_Buffer
      (D       : Disk_Acc;
       LBA     : Unsigned_64;
       Success : out Boolean);

   procedure Read_Sector
      (Drive       : System.Address;
       LBA         : Unsigned_64;
       Data_Buffer : out Caching.Sector_Data;
       Success     : out Boolean);

   procedure Write_Sector
      (Drive       : System.Address;
       LBA         : Unsigned_64;
       Data_Buffer : Caching.Sector_Data;
       Success     : out Boolean);

   procedure Read
      (Key         : System.Address;
       Offset      : Unsigned_64;
       Data        : out Operation_Data;
       Ret_Count   : out Natural;
       Success     : out Dev_Status;
       Is_Blocking : Boolean);

   procedure Write
      (Key         : System.Address;
       Offset      : Unsigned_64;
       Data        : Operation_Data;
       Ret_Count   : out Natural;
       Success     : out Dev_Status;
       Is_Blocking : Boolean);

   procedure Sync (Key : System.Address; Success : out Boolean);

   procedure Sync_Range
      (Key     : System.Address;
       Offset  : Unsigned_64;
       Count   : Unsigned_64;
       Success : out Boolean);

   procedure IO_Control
      (Key      : System.Address;
       Request  : Unsigned_64;
       Argument : System.Address;
       Extra    : out Unsigned_64;
       Success  : out Boolean);

   procedure IO_Argument
      (Key     : System.Address;
       Request : Unsigned_64;
       Usage   : out IO_Usage;
       Size    : out Natural);
   ----------------------------------------------------------------------------
   --  Library interface, see tendril/msc.h.
   type MSC_Callbacks is record
      Attach         : System.Address;
      Detach         : System.Address;
      Medium_Changed : System.Address;
   end record with Convention => C;

   TENDRIL_MSC_READ  : constant := 0;
   TENDRIL_MSC_WRITE : constant := 1;
   TENDRIL_MSC_FLUSH : constant := 2;

   type MSC_Request_Internal is record
      Prev        : System.Address := System.Null_Address;
      Next        : System.Address := System.Null_Address;
      LUN         : System.Address := System.Null_Address;
      Issued      : size_t         := 0;
      Done_Blocks : size_t         := 0;
      Pending     : size_t         := 0;
      Is_Ended    : Boolean        := False;
      Block_Size  : size_t         := 0;
   end record with Convention => C;

   type MSC_Request is record
      Op       : int;
      LBA      : Unsigned_64;
      Count    : size_t;
      Buffer   : System.Address;
      Done     : System.Address;
      Context  : System.Address;
      Status   : int;
      Internal : MSC_Request_Internal;
   end record with Convention => C;

   procedure MSC_Register (Callbacks : MSC_Callbacks)
      with Import, Convention => C, External_Name => "tendril_msc_register";

   function MSC_Device (LUN : System.Address) return System.Address
      with Import, Convention => C, External_Name => "tendril_msc_device";

   function MSC_LUN_Number (LUN : System.Address) return unsigned
      with Import, Convention => C,
           External_Name => "tendril_msc_lun_number";

   function MSC_Type (LUN : System.Address) return int
      with Import, Convention => C, External_Name => "tendril_msc_type";

   function MSC_Present (LUN : System.Address) return C_bool
      with Import, Convention => C, External_Name => "tendril_msc_present";

   function MSC_Write_Protected (LUN : System.Address) return C_bool
      with Import, Convention => C,
           External_Name => "tendril_msc_write_protected";

   function MSC_Blocks (LUN : System.Address) return Unsigned_64
      with Import, Convention => C, External_Name => "tendril_msc_blocks";

   function MSC_Block_Size (LUN : System.Address) return size_t
      with Import, Convention => C, External_Name => "tendril_msc_block_size";

   function MSC_Product (LUN : System.Address) return System.Address
      with Import, Convention => C, External_Name => "tendril_msc_product";

   function MSC_Submit
      (LUN     : System.Address;
       Request : in out MSC_Request) return int
      with Import, Convention => C, External_Name => "tendril_msc_submit";

   procedure Attach (LUN : System.Address) with Convention => C;
   procedure Detach (LUN : System.Address) with Convention => C;
   procedure Request_Done (Request : MSC_Request) with Convention => C;
end Devices.USB.Storage;
