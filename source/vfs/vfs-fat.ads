--  vfs-fat.ads: FAT FS driver.
--  Copyright (C) 2024 streaksu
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

with Synchronization;

package VFS.FAT is
   procedure Probe
      (Handle        : Device_Handle;
       Do_Read_Only  : Boolean;
       Access_Policy : Access_Time_Policy;
       Data_Addr     : out System.Address;
       Root_Ino      : out File_Inode_Number);

   procedure Remount
      (FS            : System.Address;
       Do_Read_Only  : Boolean;
       Access_Policy : Access_Time_Policy;
       Success       : out Boolean);

   procedure Unmount (FS : in out System.Address);
   ----------------------------------------------------------------------------
   procedure Get_Block_Size (FS : System.Address; Size : out Unsigned_64);

   procedure Get_Fragment_Size (FS : System.Address; Size : out Unsigned_64);

   procedure Get_Size (FS : System.Address; Size : out Unsigned_64);

   procedure Get_Inode_Count (FS : System.Address; Count : out Unsigned_64);

   procedure Get_Free_Blocks
      (FS                : System.Address;
       Free_Blocks       : out Unsigned_64;
       Free_Unprivileged : out Unsigned_64);

   procedure Get_Free_Inodes
      (FS                : System.Address;
       Free_Inodes       : out Unsigned_64;
       Free_Unprivileged : out Unsigned_64);

   function Get_Max_Length (FS : System.Address) return Unsigned_64;

   function Is_Read_Only (FS : System.Address) return Boolean;
   ----------------------------------------------------------------------------
   procedure Create_Node
      (FS         : System.Address;
       Parent_Ino : File_Inode_Number;
       Name       : String;
       Kind       : File_Type;
       Mode       : File_Mode;
       User       : Unsigned_32;
       Status     : out FS_Status;
       Made_Ino   : out File_Inode_Number);

   procedure Rename
      (FS            : System.Address;
       Source_Parent : File_Inode_Number;
       Source_Name   : String;
       Target_Parent : File_Inode_Number;
       Target_Name   : String;
       Keep          : Boolean;
       User          : Unsigned_32;
       Status        : out FS_Status);

   procedure Unlink
      (FS      : System.Address;
       Parent  : File_Inode_Number;
       Name    : String;
       User    : Unsigned_32;
       Do_Dirs : Boolean;
       Status  : out FS_Status);

   --  Look a name up in a directory the way FAT names are compared, that is,
   --  whatever the case of ASCII letters, and by short names as well.
   procedure Lookup
      (FS_Data : System.Address;
       Ino     : File_Inode_Number;
       Name    : String;
       Target  : out File_Inode_Number;
       Success : out FS_Status);

   procedure Read_Entries
      (FS_Data   : System.Address;
       Ino       : File_Inode_Number;
       Offset    : Natural;
       Entities  : out Directory_Entities;
       Ret_Count : out Natural;
       Success   : out FS_Status)
      with Pre  => Devices.Is_Initialized,
           Post => Unsigned_64 (Ret_Count) <= Unsigned_64 (Entities'Length);

   procedure Read
      (FS_Data   : System.Address;
       Ino       : File_Inode_Number;
       Offset    : Unsigned_64;
       Data      : out Operation_Data;
       Ret_Count : out Natural;
       Success   : out FS_Status);

   procedure Write
      (FS_Data   : System.Address;
       Ino       : File_Inode_Number;
       Offset    : Unsigned_64;
       Data      : Operation_Data;
       Ret_Count : out Natural;
       Success   : out FS_Status);

   procedure Stat
      (Data    : System.Address;
       Ino     : File_Inode_Number;
       S       : out File_Stat;
       Success : out FS_Status);

   procedure Truncate
      (Data     : System.Address;
       Ino      : File_Inode_Number;
       New_Size : Unsigned_64;
       Status   : out FS_Status);

   procedure Change_Mode
      (Data   : System.Address;
       Ino    : File_Inode_Number;
       Mode   : File_Mode;
       Status : out FS_Status);

   procedure Change_Owner
      (Data   : System.Address;
       Ino    : File_Inode_Number;
       Owner  : Unsigned_32;
       Group  : Unsigned_32;
       Status : out FS_Status);

   procedure Change_Access_Times
      (Data               : System.Address;
       Ino                : File_Inode_Number;
       Access_Seconds     : Unsigned_64;
       Access_Nanoseconds : Unsigned_64;
       Modify_Seconds     : Unsigned_64;
       Modify_Nanoseconds : Unsigned_64;
       Status             : out FS_Status);

   procedure Synchronize (Data : System.Address; Status : out FS_Status);

   procedure Synchronize
      (Data      : System.Address;
       Ino       : File_Inode_Number;
       Data_Only : Boolean;
       Status    : out FS_Status);

private

   Boot_Signature : constant := 16#AA55#;

   type FAT_Bytes is array (Natural range <>) of Unsigned_8;

   --  The boot sector as FAT32 lays it out. FAT12 and FAT16 share everything
   --  up to Large_Sector_Count, and keep other things where the rest is.
   type BIOS_Parameter_Block is record
      Infinite_Loop         : FAT_Bytes (1 .. 3);
      OEM_Identifier        : Unsigned_64;
      Bytes_Per_Sector      : Unsigned_16;
      Sectors_Per_Cluster   : Unsigned_8;
      Reserved_Sectors      : Unsigned_16;
      FAT_Count             : Unsigned_8;
      Root_Entry_Count      : Unsigned_16;
      Sector_Count          : Unsigned_16; --  If 0, read Large.
      Media_Descriptor_Type : Unsigned_8;
      Sectors_Per_FAT_Old   : Unsigned_16; --  Only for FAT12-FAT16.
      Sectors_Per_Track     : Unsigned_16;
      Head_Count            : Unsigned_16;
      Hidden_Sector_Count   : Unsigned_32;
      Large_Sector_Count    : Unsigned_32;
      Sectors_Per_FAT       : Unsigned_32;
      Flags                 : Unsigned_16;
      FAT_Version_Number    : Unsigned_16;
      Root_Entry_Cluster    : Unsigned_32;
      FSInfo_Sector         : Unsigned_16;
      Backup_MBR_Sector     : Unsigned_16;
      Reserved              : FAT_Bytes (1 .. 12);
      Drive_Number          : Unsigned_8;
      NT_FLags              : Unsigned_8;
      Signature             : Unsigned_8;
      Volume_ID_Serial      : Unsigned_32;
      Volume_Label          : String (1 .. 11);
      System_Identifier     : String (1 .. 8);
      Boot_Code             : FAT_Bytes (1 .. 420);
      Boot_Signature        : Unsigned_16;
   end record with Size => 4096;
   for BIOS_Parameter_Block use record
      Infinite_Loop         at 0 range    0 ..   23;
      OEM_Identifier        at 0 range   24 ..   87;
      Bytes_Per_Sector      at 0 range   88 ..  103;
      Sectors_Per_Cluster   at 0 range  104 ..  111;
      Reserved_Sectors      at 0 range  112 ..  127;
      FAT_Count             at 0 range  128 ..  135;
      Root_Entry_Count      at 0 range  136 ..  151;
      Sector_Count          at 0 range  152 ..  167;
      Media_Descriptor_Type at 0 range  168 ..  175;
      Sectors_Per_FAT_Old   at 0 range  176 ..  191;
      Sectors_Per_Track     at 0 range  192 ..  207;
      Head_Count            at 0 range  208 ..  223;
      Hidden_Sector_Count   at 0 range  224 ..  255;
      Large_Sector_Count    at 0 range  256 ..  287;
      Sectors_Per_FAT       at 0 range  288 ..  319;
      Flags                 at 0 range  320 ..  335;
      FAT_Version_Number    at 0 range  336 ..  351;
      Root_Entry_Cluster    at 0 range  352 ..  383;
      FSInfo_Sector         at 0 range  384 ..  399;
      Backup_MBR_Sector     at 0 range  400 ..  415;
      Reserved              at 0 range  416 ..  511;
      Drive_Number          at 0 range  512 ..  519;
      NT_FLags              at 0 range  520 ..  527;
      Signature             at 0 range  528 ..  535;
      Volume_ID_Serial      at 0 range  536 ..  567;
      Volume_Label          at 0 range  568 ..  655;
      System_Identifier     at 0 range  656 ..  719;
      Boot_Code             at 0 range  720 .. 4079;
      Boot_Signature        at 0 range 4080 .. 4095;
   end record;

   --  Bit 7 of the FAT32 flags stops the FATs being mirrored, and then bits
   --  0 to 3 pick the one in use.
   Flags_No_Mirroring : constant := 16#80#;
   Flags_Active_FAT   : constant := 16#0F#;

   --  FAT32 keeps a hint of how many clusters are free and where to look for
   --  one in a sector of its own.
   FSInfo_Lead_Signature   : constant := 16#4161_5252#;
   FSInfo_Struct_Signature : constant := 16#6141_7272#;
   FSInfo_Trail_Signature  : constant := 16#AA55_0000#;
   FSInfo_Unknown          : constant := 16#FFFF_FFFF#;
   FSInfo_Hints_Offset     : constant := 488;
   type FSInfo_Sector is record
      Lead_Signature   : Unsigned_32;
      Reserved_1       : FAT_Bytes (1 .. 480);
      Struct_Signature : Unsigned_32;
      Free_Count       : Unsigned_32;
      Next_Free        : Unsigned_32;
      Reserved_2       : FAT_Bytes (1 .. 12);
      Trail_Signature  : Unsigned_32;
   end record with Size => 4096;
   for FSInfo_Sector use record
      Lead_Signature   at 0 range    0 ..   31;
      Reserved_1       at 0 range   32 .. 3871;
      Struct_Signature at 0 range 3872 .. 3903;
      Free_Count       at 0 range 3904 .. 3935;
      Next_Free        at 0 range 3936 .. 3967;
      Reserved_2       at 0 range 3968 .. 4063;
      Trail_Signature  at 0 range 4064 .. 4095;
   end record;

   Directory_Read_Only : constant := 2#000001#;
   Directory_Hidden    : constant := 2#000010#;
   Directory_System    : constant := 2#000100#;
   Directory_Volume_ID : constant := 2#001000#;
   Directory_Directory : constant := 2#010000#;
   Directory_Archive   : constant := 2#100000#;
   Directory_LFN       : constant := 2#001111#;
   Directory_LFN_Mask  : constant := 2#111111#;
   type Directory_Entry is record
      Name               : String (1 .. 11);
      Attributes         : Unsigned_8;
      Case_Flags         : Unsigned_8;
      Creation_Tenths    : Unsigned_8;
      Creation_Time      : Unsigned_16;
      Creation_Date      : Unsigned_16;
      Access_Date        : Unsigned_16;
      First_Cluster_High : Unsigned_16;
      Modification_Time  : Unsigned_16;
      Modification_Date  : Unsigned_16;
      First_Cluster_Low  : Unsigned_16;
      Size               : Unsigned_32;
   end record with Size => 256;
   for Directory_Entry use record
      Name               at 0 range   0 ..  87;
      Attributes         at 0 range  88 ..  95;
      Case_Flags         at 0 range  96 .. 103;
      Creation_Tenths    at 0 range 104 .. 111;
      Creation_Time      at 0 range 112 .. 127;
      Creation_Date      at 0 range 128 .. 143;
      Access_Date        at 0 range 144 .. 159;
      First_Cluster_High at 0 range 160 .. 175;
      Modification_Time  at 0 range 176 .. 191;
      Modification_Date  at 0 range 192 .. 207;
      First_Cluster_Low  at 0 range 208 .. 223;
      Size               at 0 range 224 .. 255;
   end record;
   Entry_Size : constant := 32;

   Empty_Entry : constant Directory_Entry :=
      (Name               => [others => ' '],
       Attributes         => 0,
       Case_Flags         => 0,
       Creation_Tenths    => 0,
       Creation_Time      => 0,
       Creation_Date      => 0,
       Access_Date        => 0,
       First_Cluster_High => 0,
       Modification_Time  => 0,
       Modification_Date  => 0,
       First_Cluster_Low  => 0,
       Size               => 0);

   --  Windows NT keeps here whether the parts of a short name are lowercase.
   Case_Lower_Base : constant := 16#08#;
   Case_Lower_Ext  : constant := 16#10#;

   --  Long names are kept in UTF-16 in the entries before the one they name,
   --  13 units to an entry, the last part first and flagged as such. Each
   --  entry has the checksum of the short name.
   Long_Name_Last  : constant := 16#40#;
   Long_Name_Units : constant := 13;
   Max_Long_Parts  : constant := 20;
   type Long_Name_Entry is record
      Order         : Unsigned_8;
      Name_1        : FAT_Bytes (1 .. 10);
      Attributes    : Unsigned_8;
      Entry_Type    : Unsigned_8;
      Checksum      : Unsigned_8;
      Name_2        : FAT_Bytes (1 .. 12);
      First_Cluster : Unsigned_16;
      Name_3        : FAT_Bytes (1 .. 4);
   end record with Size => 256;
   for Long_Name_Entry use record
      Order         at 0 range   0 ..   7;
      Name_1        at 0 range   8 ..  87;
      Attributes    at 0 range  88 ..  95;
      Entry_Type    at 0 range  96 .. 103;
      Checksum      at 0 range 104 .. 111;
      Name_2        at 0 range 112 .. 207;
      First_Cluster at 0 range 208 .. 223;
      Name_3        at 0 range 224 .. 255;
   end record;

   type Name_Units is array (Natural range <>) of Unsigned_16;
   subtype Unit_Index is Positive range 1 .. Long_Name_Units;
   Max_Name_Units : constant := 255;

   --  A name starting with these marks a free entry or the end of the
   --  directory, and one starting with the escape stands for the former.
   Free_Marker    : constant Character := Character'Val (16#E5#);
   End_Marker     : constant Character := Character'Val (16#00#);
   Escaped_Marker : constant Character := Character'Val (16#05#);

   --  What a FAT entry holds once widened to the 28 bits of FAT32, so that
   --  the special values of all three kinds read the same.
   Bad_Cluster  : constant := 16#0FFF_FFF7#;
   End_Of_Chain : constant := 16#0FFF_FFF8#;
   Chain_End    : constant := 16#0FFF_FFFF#;

   --  Nothing bigger than this fits in the size of an entry.
   Max_File_Size : constant := 16#FFFF_FFFF#;

   --  FAT doesn't have a notion of inodes, but Ironclad requires it, that's
   --  how POSIX works. Inode numbers are the disk offset of the entry of a
   --  file, except for the root, which has no entry and gets a number no
   --  entry has.
   Root_Inode : constant := 2;

   --  An entry moved by a rename keeps the number it had for as long as the
   --  filesystem stays mounted, and a new entry put where a moved one goes
   --  by gets a number past any offset, starting from this one.
   First_Made_Inode : constant := 2 ** 62;

   --  No directory can be larger than this many entries.
   Max_Directory_Entries : constant := 65_536;

   type FAT_Kind is (FAT12, FAT16, FAT32);

   --  Maps from numbers to numbers, in a power of two of slots, the free
   --  ones of which have a key of 0 and those of removed pairs the largest.
   Empty_Key   : constant := 0;
   Removed_Key : constant := Unsigned_64'Last;
   type Number_Pair is record
      Key   : Unsigned_64;
      Value : Unsigned_64;
   end record;
   type Number_Pairs     is array (Natural range <>) of Number_Pair;
   type Number_Pairs_Acc is access Number_Pairs;
   type Number_Map is record
      Pairs : Number_Pairs_Acc;
      Used  : Natural; --  Slots taken, those of removed pairs included.
      Count : Natural;
   end record;

   --  Chains are walked from their start, which for a big file takes long.
   --  Where a few of them got last is kept to walk on from there instead.
   type Chain_Position is record
      First   : Unsigned_32;
      Index   : Unsigned_32;
      Cluster : Unsigned_32;
   end record;
   type Chain_Positions is array (1 .. 4) of Chain_Position;

   --  Where in a directory a walk through its entries is. Directories are
   --  named by their first cluster, 0 being the root, and the root of FAT12
   --  and FAT16 is a region of its own instead of a chain.
   type Directory_Walk is record
      Directory : Unsigned_32;
      Index     : Unsigned_32;
      Cluster   : Unsigned_32;
      Offset    : Unsigned_64; --  Of the entry walked to, 0 past the end.
   end record;

   type FAT_Data is record
      Mutex         : aliased Synchronization.Readers_Writer_Lock;
      Handle        : Device_Handle;
      Is_Read_Only  : Boolean;
      Kind          : FAT_Kind;
      Cluster_Size  : Unsigned_32;
      Cluster_Count : Unsigned_32;
      FAT_Offset    : Unsigned_64;
      FAT_Size      : Unsigned_64;
      FAT_Count     : Unsigned_32;
      Active_FAT    : Unsigned_32;
      Is_Mirrored   : Boolean;
      Root_Cluster  : Unsigned_32;
      Root_Offset   : Unsigned_64;
      Root_Entries  : Unsigned_32;
      Data_Offset   : Unsigned_64;
      Volume_Size   : Unsigned_64;
      Free_Count    : Unsigned_32;
      Free_Known    : Boolean;
      Free_Counted  : Boolean;     --  Not just taken from the FSInfo hint.
      Next_Free     : Unsigned_32;
      FSInfo_Offset : Unsigned_64; --  0 when there is none to keep.
      FSInfo_Dirty  : Boolean;

      --  Readers only hold the lock as such, so what they remember has a
      --  semaphore of its own.
      Memo_Lock     : aliased Synchronization.Binary_Semaphore;
      Chains        : Chain_Positions;
      Next_Chain    : Natural range Chain_Positions'Range;

      --  Where the last entry handed out by Read_Entries is, so that the
      --  calls the VFS makes for one directory do not start over each time.
      Listed_Ino    : File_Inode_Number;
      Listed_Count  : Natural;
      Listed_Walk   : Directory_Walk;

      Moved_Inodes  : Number_Map; --  From number to the offset of the entry.
      Moved_Entries : Number_Map; --  From offset of the entry to number.
      Next_Inode    : Unsigned_64;

      --  Where the entries of directories are, by their first cluster, which
      --  is what a '..' goes by. It is filled by readers, so it has a lock of
      --  its own, and what it says is checked before being believed.
      Cache_Mutex   : aliased Synchronization.Mutex;
      Directories   : Number_Map;

      --  How many directories each directory has in it, which is what links
      --  it has besides its own name and '.', counted when first asked for.
      --  It goes by Directory_Key, and shares the lock above.
      Subdirectories : Number_Map;
   end record;
   type FAT_Data_Acc is access all FAT_Data;

   --  A file or directory, as found from its inode number, with the offset
   --  of its entry, which is 0 for the root.
   type FAT_Node is record
      Ent     : Directory_Entry;
      Offset  : Unsigned_64;
      Kind    : File_Type;
      Cluster : Unsigned_32;
      Size    : Unsigned_32;
   end record;

   --  The entries a file or directory takes up in a directory, those of its
   --  long name first and the one its inode is last.
   type Slot_Offsets is array (1 .. Max_Long_Parts + 1) of Unsigned_64;

   --  A file or directory, as found in a directory.
   type Entry_Info is record
      Ent      : Directory_Entry;
      Offset   : Unsigned_64;
      Slots    : Slot_Offsets;
      Slot_Len : Natural range 0 .. Slot_Offsets'Last;
      Name     : String (1 .. 255);
      Name_Len : Natural range 0 .. 255;
   end record;

   Empty_Info : constant Entry_Info :=
      (Ent      => Empty_Entry,
       Offset   => 0,
       Slots    => [others => 0],
       Slot_Len => 0,
       Name     => [others => ' '],
       Name_Len => 0);

   procedure Get_Node
      (Data   : not null FAT_Data_Acc;
       Ino    : File_Inode_Number;
       Node   : out FAT_Node;
       Status : out FS_Status);

   --  The inode number an entry of a directory goes by, the dot ones being
   --  given that of what they stand for.
   procedure Entry_Inode
      (Data      : not null FAT_Data_Acc;
       Directory : File_Inode_Number;
       Info      : Entry_Info;
       Ino       : out File_Inode_Number);

   --  Find the entry of a directory by its first cluster, looking in its
   --  parent when the cache does not know.
   procedure Find_Directory
      (Data    : not null FAT_Data_Acc;
       Cluster : Unsigned_32;
       Offset  : out Unsigned_64;
       Success : out Boolean);

   --  Have the cache know where the entry of a directory is, or that it is
   --  gone when the offset is 0.
   procedure Note_Directory
      (Data    : not null FAT_Data_Acc;
       Cluster : Unsigned_32;
       Offset  : Unsigned_64);

   --  How many directories there are in a directory, '.' and '..' aside.
   procedure Count_Subdirectories
      (Data      : not null FAT_Data_Acc;
       Directory : Unsigned_32;
       Count     : out Natural;
       Success   : out Boolean);

   --  Have the count of a directory be counted again when next asked for.
   procedure Forget_Subdirectories
      (Data      : not null FAT_Data_Acc;
       Directory : Unsigned_32);

   --  The inode number of the entry at an offset.
   function Get_Inode
      (Data   : not null FAT_Data_Acc;
       Offset : Unsigned_64) return File_Inode_Number;

   --  The offset of the entry an inode number goes with, 0 if there is none.
   function Get_Offset
      (Data : not null FAT_Data_Acc;
       Ino  : File_Inode_Number) return Unsigned_64;

   --  Give the entry just put at an offset its inode number.
   procedure Add_Inode
      (Data   : not null FAT_Data_Acc;
       Offset : Unsigned_64;
       Ino    : out File_Inode_Number);

   --  Have the inode number of an entry follow it to another offset.
   procedure Move_Inode
      (Data : not null FAT_Data_Acc;
       From : Unsigned_64;
       To   : Unsigned_64);

   --  Forget about an entry that is gone.
   procedure Drop_Inode
      (Data   : not null FAT_Data_Acc;
       Offset : Unsigned_64);

   procedure Read_Entry
      (Data    : not null FAT_Data_Acc;
       Offset  : Unsigned_64;
       Result  : out Directory_Entry;
       Success : out Boolean);

   procedure Write_Entry
      (Data    : not null FAT_Data_Acc;
       Offset  : Unsigned_64;
       Ent     : Directory_Entry;
       Success : out Boolean);

   procedure Start_Walk
      (Data      : not null FAT_Data_Acc;
       Directory : Unsigned_32;
       Walk      : out Directory_Walk);

   procedure Advance_Walk
      (Data    : not null FAT_Data_Acc;
       Walk    : in out Directory_Walk;
       Success : out Boolean);

   --  Read what the next file or directory listed from a walk is, and leave
   --  the walk past it. Found is False at the end of the directory.
   procedure Next_Entry
      (Data    : not null FAT_Data_Acc;
       Walk    : in out Directory_Walk;
       Info    : out Entry_Info;
       Found   : out Boolean;
       Success : out Boolean);

   --  Look for a name in a directory the way Lookup does, one that is the
   --  same to the byte being taken over others.
   procedure Find_Entry
      (Data      : not null FAT_Data_Acc;
       Directory : Unsigned_32;
       Name      : String;
       Info      : out Entry_Info;
       Found     : out Boolean;
       Success   : out Boolean);

   --  Look for what a new name in a directory clashes with, ignoring the
   --  entry at Skip, and pick the short name to go with it. Names clash with
   --  long or short ones that only differ in the case of ASCII letters.
   procedure Check_Name
      (Data      : not null FAT_Data_Acc;
       Directory : Unsigned_32;
       Name      : String;
       Skip      : Unsigned_64;
       Short     : out String;
       Has_Long  : out Boolean;
       Clash     : out Entry_Info;
       Clashes   : out Boolean;
       Status    : out FS_Status)
      with Pre => Short'Length = 11;

   --  Find room for a run of entries in a directory, growing it if needed.
   procedure Find_Free_Run
      (Data      : not null FAT_Data_Acc;
       Directory : Unsigned_32;
       Count     : Positive;
       Slots     : out Slot_Offsets;
       Status    : out FS_Status)
      with Pre => Count <= Slot_Offsets'Last;

   --  Write a short entry and the long name before it, if Parts is not 0.
   procedure Put_Entries
      (Data    : not null FAT_Data_Acc;
       Slots   : Slot_Offsets;
       Parts   : Natural;
       Ent     : Directory_Entry;
       Units   : Name_Units;
       Success : out Boolean)
      with Pre => Parts < Slot_Offsets'Last;

   procedure Delete_Entries
      (Data    : not null FAT_Data_Acc;
       Info    : Entry_Info;
       Success : out Boolean);

   --  Take a cluster for a new directory, with its dot entries in it.
   procedure Make_Directory
      (Data    : not null FAT_Data_Acc;
       Ent     : in out Directory_Entry;
       Parent  : Unsigned_32;
       Cluster : out Unsigned_32;
       Status  : out FS_Status);

   procedure Is_Empty
      (Data      : not null FAT_Data_Acc;
       Directory : Unsigned_32;
       Empty     : out Boolean;
       Success   : out Boolean);

   --  Whether a directory is the one named by Ancestor or lies under it,
   --  going up through the '..' entries.
   procedure Is_Under
      (Data     : not null FAT_Data_Acc;
       Dir      : Unsigned_32;
       Ancestor : Unsigned_32;
       Result   : out Boolean;
       Success  : out Boolean);

   --  Set the time a directory was last changed, if it has an entry for it.
   procedure Touch_Directory
      (Data : not null FAT_Data_Acc;
       Ino  : File_Inode_Number);

   procedure Forget_Listing (Data : not null FAT_Data_Acc);

   procedure Get_FAT_Entry
      (Data    : not null FAT_Data_Acc;
       Cluster : Unsigned_32;
       Value   : out Unsigned_32;
       Success : out Boolean);

   --  Follow a chain one link, giving 0 past its end. A link to anything that
   --  is not a cluster of the volume fails.
   procedure Next_Cluster
      (Data    : not null FAT_Data_Acc;
       Cluster : Unsigned_32;
       Next    : out Unsigned_32;
       Success : out Boolean);

   --  Find the cluster at an index of a chain, or the last one and its
   --  index if the chain is shorter.
   procedure Walk_Chain
      (Data    : not null FAT_Data_Acc;
       First   : Unsigned_32;
       Index   : Unsigned_32;
       Cluster : out Unsigned_32;
       Reached : out Unsigned_32;
       Success : out Boolean);

   procedure Remember_Chain
      (Data    : not null FAT_Data_Acc;
       First   : Unsigned_32;
       Index   : Unsigned_32;
       Cluster : Unsigned_32);

   procedure Forget_Chain
      (Data  : not null FAT_Data_Acc;
       First : Unsigned_32);

   --  Set the entry of a cluster in every FAT that is kept.
   procedure Set_FAT_Entry
      (Data    : not null FAT_Data_Acc;
       Cluster : Unsigned_32;
       Value   : Unsigned_32;
       Success : out Boolean);

   --  Take a free cluster, as the end of a chain of its own.
   procedure Allocate_Cluster
      (Data    : not null FAT_Data_Acc;
       Cluster : out Unsigned_32;
       Status  : out FS_Status);

   --  Give back a chain from a cluster on.
   procedure Free_Chain
      (Data    : not null FAT_Data_Acc;
       First   : Unsigned_32;
       Success : out Boolean);

   --  Give back what a chain has past what Size needs.
   procedure Fit_Chain
      (Data    : not null FAT_Data_Acc;
       First   : Unsigned_32;
       Size    : Unsigned_64;
       Success : out Boolean);

   --  Find the cluster at an index of a chain, taking clusters to make the
   --  chain that long if needed, and the first of them if it has none.
   procedure Grow_Chain
      (Data    : not null FAT_Data_Acc;
       First   : in out Unsigned_32;
       Index   : Unsigned_32;
       Cluster : out Unsigned_32;
       Status  : out FS_Status);

   --  Write to the data of a file, growing its chain as needed. Running out
   --  of room midway still counts as success if anything was written.
   procedure Write_Data
      (Data    : not null FAT_Data_Acc;
       First   : in out Unsigned_32;
       Offset  : Unsigned_64;
       Buffer  : Operation_Data;
       Written : out Natural;
       Status  : out FS_Status);

   --  FAT has no holes, so what a file grows by has to be written out.
   procedure Zero_Data
      (Data    : not null FAT_Data_Acc;
       First   : in out Unsigned_32;
       Offset  : Unsigned_64;
       Count   : Unsigned_64;
       Written : out Unsigned_64;
       Status  : out FS_Status);

   procedure Zero_Cluster
      (Data    : not null FAT_Data_Acc;
       Cluster : Unsigned_32;
       Success : out Boolean);

   procedure Write_FSInfo (Data : not null FAT_Data_Acc);

   procedure Count_Free_Clusters
      (Data    : not null FAT_Data_Acc;
       Success : out Boolean);

   --  Turn a short name into how it is shown, with its case flags applied.
   procedure Compose_Short_Name
      (Ent    : Directory_Entry;
       Result : out String;
       Length : out Natural);

   --  Turn a long name into UTF-8, failing for one that cannot be shown.
   procedure From_UTF16
      (Units   : Name_Units;
       Result  : out String;
       Length  : out Natural;
       Success : out Boolean);

   procedure Put_UTF8
      (Code    : Unsigned_32;
       Result  : in out String;
       Length  : in out Natural;
       Success : out Boolean);

   function Get_Unit
      (Long  : Long_Name_Entry;
       Index : Unit_Index) return Unsigned_16;

   procedure Set_Unit
      (Long  : in out Long_Name_Entry;
       Index : Unit_Index;
       Value : Unsigned_16);

   function Name_Checksum (Name : String) return Unsigned_8;

   --  Check that a name can be stored, and turn it into UTF-16.
   procedure To_UTF16
      (Name    : String;
       Units   : out Name_Units;
       Count   : out Natural;
       Success : out Boolean);

   --  Get the short name of a name that can do without a long one.
   procedure Get_Short_Name
      (Name  : String;
       Short : out String;
       Fits  : out Boolean)
      with Pre => Short'Length = 11;

   --  Make up the short name of a long one, as it is before a numeric tail
   --  is added. Lossy tells whether characters were replaced on the way.
   procedure Make_Basis
      (Name     : String;
       Basis    : out String;
       Base_Len : out Natural;
       Lossy    : out Boolean)
      with Pre => Basis'Length = 11;

   --  Whether two names are the same but for the case of ASCII letters.
   function Same_Name (Left, Right : String) return Boolean;

   procedure Get_Now
      (Date     : out Unsigned_16;
       Day_Time : out Unsigned_16;
       Tenths   : out Unsigned_8);

   procedure From_Epoch
      (Epoch    : Unsigned_64;
       Date     : out Unsigned_16;
       Day_Time : out Unsigned_16);

   function To_Epoch (Date, Day_Time : Unsigned_16) return Unsigned_64;

   function Is_Valid_Cluster
      (Data    : not null FAT_Data_Acc;
       Cluster : Unsigned_32) return Boolean
   is (Cluster >= 2 and then Cluster - 2 < Data.Cluster_Count);

   function Cluster_Offset
      (Data    : not null FAT_Data_Acc;
       Cluster : Unsigned_32) return Unsigned_64
   is (Data.Data_Offset +
       Unsigned_64 (Cluster - 2) * Unsigned_64 (Data.Cluster_Size))
   with Pre => Is_Valid_Cluster (Data, Cluster);

   function First_Cluster
      (Data : not null FAT_Data_Acc;
       Ent  : Directory_Entry) return Unsigned_32
   is (if Data.Kind = FAT32
       then Shift_Left (Unsigned_32 (Ent.First_Cluster_High), 16) or
            Unsigned_32 (Ent.First_Cluster_Low)
       else Unsigned_32 (Ent.First_Cluster_Low));

   function Set_First_Cluster
      (Data    : not null FAT_Data_Acc;
       Ent     : Directory_Entry;
       Cluster : Unsigned_32) return Directory_Entry
   is ((Ent with delta
        First_Cluster_Low  => Unsigned_16'Mod (Cluster),
        First_Cluster_High => (if Data.Kind = FAT32
                               then Unsigned_16'Mod (Shift_Right (Cluster, 16))
                               else 0)));

   function Get_Type (Attributes : Unsigned_8) return File_Type is
      (if (Attributes and Directory_Directory) /= 0 then File_Directory
       else File_Regular);

   --  Directories go by their first cluster, but the root by 0, which maps
   --  cannot take as a key.
   function Directory_Key (Directory : Unsigned_32) return Unsigned_64 is
      (if Directory = 0 then 1 else Unsigned_64 (Directory));

   function Is_Dot_Entry (Ent : Directory_Entry) return Boolean is
      (Ent.Name = ".          " or Ent.Name = "..         ");

   function Is_Long_Name (Ent : Directory_Entry) return Boolean is
      ((Ent.Attributes and Directory_LFN_Mask) = Directory_LFN);

   --  What a short name may have, besides characters past ASCII.
   function Is_Short_Char (C : Character) return Boolean is
      (C in 'A' .. 'Z' | '0' .. '9' | '$' | '%' | ''' | '-' | '_' | '@' |
            '~' | '`' | '!' | '(' | ')' | '{' | '}' | '^' | '#' | '&');
   ----------------------------------------------------------------------------
   procedure Map_Get
      (Map   : Number_Map;
       Key   : Unsigned_64;
       Value : out Unsigned_64;
       Found : out Boolean);

   procedure Map_Set
      (Map   : in out Number_Map;
       Key   : Unsigned_64;
       Value : Unsigned_64);

   procedure Map_Remove (Map : in out Number_Map; Key : Unsigned_64);

   procedure Map_Free (Map : in out Number_Map);
   procedure Map_Grow (Map : in out Number_Map);

   --  Where looking for a key in a map starts.
   function Map_Index (Map : Number_Map; Key : Unsigned_64) return Natural
      with Pre => Map.Pairs /= null;
end VFS.FAT;
