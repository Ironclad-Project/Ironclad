--  vfs-fat.adb: FAT FS driver.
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

with Arch.Clocks;
with Messages;
with System.Address_To_Access_Conversions;
with Ada.Unchecked_Conversion;
with Ada.Unchecked_Deallocation;
with Ada.Characters.Handling;
with Time;

package body VFS.FAT with SPARK_Mode => Off is
   package Conv is new System.Address_To_Access_Conversions (FAT_Data);
   procedure Free is new Ada.Unchecked_Deallocation (FAT_Data, FAT_Data_Acc);
   procedure Free is new Ada.Unchecked_Deallocation
      (Operation_Data, Operation_Data_Acc);
   procedure Free is new Ada.Unchecked_Deallocation
      (Number_Pairs, Number_Pairs_Acc);
   function To_Long_Name is new Ada.Unchecked_Conversion
      (Directory_Entry, Long_Name_Entry);

   --  All files in FAT have the same permissions, since FAT does not handle
   --  permissions, except for the read-only attribute taking write away.
   File_Permissions  : constant := 8#755#;
   Write_Permissions : constant := 8#222#;

   --  Short names are in an OEM code page, which is taken to be 437 for the
   --  characters past ASCII.
   CP437 : constant array (Unsigned_8 range 16#80# .. 16#FF#) of Unsigned_16 :=
      [16#00C7#, 16#00FC#, 16#00E9#, 16#00E2#, 16#00E4#, 16#00E0#, 16#00E5#,
       16#00E7#, 16#00EA#, 16#00EB#, 16#00E8#, 16#00EF#, 16#00EE#, 16#00EC#,
       16#00C4#, 16#00C5#, 16#00C9#, 16#00E6#, 16#00C6#, 16#00F4#, 16#00F6#,
       16#00F2#, 16#00FB#, 16#00F9#, 16#00FF#, 16#00D6#, 16#00DC#, 16#00A2#,
       16#00A3#, 16#00A5#, 16#20A7#, 16#0192#, 16#00E1#, 16#00ED#, 16#00F3#,
       16#00FA#, 16#00F1#, 16#00D1#, 16#00AA#, 16#00BA#, 16#00BF#, 16#2310#,
       16#00AC#, 16#00BD#, 16#00BC#, 16#00A1#, 16#00AB#, 16#00BB#, 16#2591#,
       16#2592#, 16#2593#, 16#2502#, 16#2524#, 16#2561#, 16#2562#, 16#2556#,
       16#2555#, 16#2563#, 16#2551#, 16#2557#, 16#255D#, 16#255C#, 16#255B#,
       16#2510#, 16#2514#, 16#2534#, 16#252C#, 16#251C#, 16#2500#, 16#253C#,
       16#255E#, 16#255F#, 16#255A#, 16#2554#, 16#2569#, 16#2566#, 16#2560#,
       16#2550#, 16#256C#, 16#2567#, 16#2568#, 16#2564#, 16#2565#, 16#2559#,
       16#2558#, 16#2552#, 16#2553#, 16#256B#, 16#256A#, 16#2518#, 16#250C#,
       16#2588#, 16#2584#, 16#258C#, 16#2590#, 16#2580#, 16#03B1#, 16#00DF#,
       16#0393#, 16#03C0#, 16#03A3#, 16#03C3#, 16#00B5#, 16#03C4#, 16#03A6#,
       16#0398#, 16#03A9#, 16#03B4#, 16#221E#, 16#03C6#, 16#03B5#, 16#2229#,
       16#2261#, 16#00B1#, 16#2265#, 16#2264#, 16#2320#, 16#2321#, 16#00F7#,
       16#2248#, 16#00B0#, 16#2219#, 16#00B7#, 16#221A#, 16#207F#, 16#00B2#,
       16#25A0#, 16#00A0#];

   procedure Probe
      (Handle        : Device_Handle;
       Do_Read_Only  : Boolean;
       Access_Policy : Access_Time_Policy;
       Data_Addr     : out System.Address;
       Root_Ino      : out File_Inode_Number)
   is
      pragma Unreferenced (Access_Policy);

      BP        : BIOS_Parameter_Block;
      BP_Data   : Operation_Data (1 .. BIOS_Parameter_Block'Size / 8)
         with Import, Address => BP'Address;
      Info      : FSInfo_Sector;
      Info_Data : Operation_Data (1 .. FSInfo_Sector'Size / 8)
         with Import, Address => Info'Address;
      Data      : FAT_Data_Acc;
      Ret_Count : Natural;
      Success   : Devices.Dev_Status;
      Kind      : FAT_Kind;
      Active    : Unsigned_32 := 0;
      Sector_Sz, Per_Cluster, FAT_Sectors, Total, Root_Sectors : Unsigned_64;
      Meta, Clusters, Max_Clusters, Needed : Unsigned_64;
   begin
      Data_Addr := System.Null_Address;
      Root_Ino  := 0;

      Devices.Read (Handle, 0, BP_Data, Ret_Count, Success);
      if Success /= Devices.Dev_Success or
         Ret_Count /= BP_Data'Length    or
         BP.Boot_Signature /= Boot_Signature
      then
         return;
      end if;

      --  Plenty that is not FAT has the signature as well, so check that what
      --  everything below divides by and goes by makes sense.
      Sector_Sz   := Unsigned_64 (BP.Bytes_Per_Sector);
      Per_Cluster := Unsigned_64 (BP.Sectors_Per_Cluster);
      FAT_Sectors := (if BP.Sectors_Per_FAT_Old /= 0
                      then Unsigned_64 (BP.Sectors_Per_FAT_Old)
                      else Unsigned_64 (BP.Sectors_Per_FAT));
      Total       := (if BP.Sector_Count /= 0
                      then Unsigned_64 (BP.Sector_Count)
                      else Unsigned_64 (BP.Large_Sector_Count));
      if (Sector_Sz /= 512  and Sector_Sz /= 1024 and
          Sector_Sz /= 2048 and Sector_Sz /= 4096)    or else
         Per_Cluster = 0                              or else
         (Per_Cluster and (Per_Cluster - 1)) /= 0     or else
         BP.Reserved_Sectors = 0                      or else
         BP.FAT_Count = 0                             or else
         FAT_Sectors = 0                              or else
         (BP.Media_Descriptor_Type /= 16#F0# and
          BP.Media_Descriptor_Type < 16#F8#)
      then
         return;
      end if;

      Root_Sectors := (Unsigned_64 (BP.Root_Entry_Count) * Entry_Size +
                       Sector_Sz - 1) / Sector_Sz;
      Meta := Unsigned_64 (BP.Reserved_Sectors) +
              Unsigned_64 (BP.FAT_Count) * FAT_Sectors + Root_Sectors;
      if Total <= Meta then
         return;
      end if;
      Clusters := (Total - Meta) / Per_Cluster;

      --  The count of clusters gives the kind, but a FAT32 boot sector is
      --  told apart by it, as it leaves the size of a FAT16 FAT at 0.
      if BP.Sectors_Per_FAT_Old = 0 then
         Kind         := FAT32;
         Max_Clusters := 16#0FFF_FFF5#;
         Needed       := (Clusters + 2) * 4;
      elsif Clusters < 4085 then
         Kind         := FAT12;
         Max_Clusters := 4084;
         Needed       := ((Clusters + 2) * 3 + 1) / 2;
      else
         Kind         := FAT16;
         Max_Clusters := 65_524;
         Needed       := (Clusters + 2) * 2;
      end if;
      if Clusters = 0 or Clusters > Max_Clusters or
         Needed > FAT_Sectors * Sector_Sz
      then
         return;
      end if;

      if Kind = FAT32 then
         if BP.Root_Entry_Cluster < 2 or else
            Unsigned_64 (BP.Root_Entry_Cluster) - 2 >= Clusters
         then
            return;
         end if;
         if (BP.Flags and Flags_No_Mirroring) /= 0 then
            Active := Unsigned_32 (BP.Flags and Flags_Active_FAT);
            if Active >= Unsigned_32 (BP.FAT_Count) then
               return;
            end if;
         end if;
      elsif BP.Root_Entry_Count = 0 then
         return;
      end if;

      Data := new FAT_Data'
         (Mutex          => Synchronization.Unlocked_RW_Lock,
          Handle         => Handle,
          Is_Read_Only   => Do_Read_Only or Devices.Is_Read_Only (Handle),
          Kind           => Kind,
          Cluster_Size   => Unsigned_32 (Sector_Sz * Per_Cluster),
          Cluster_Count  => Unsigned_32 (Clusters),
          FAT_Offset     => Unsigned_64 (BP.Reserved_Sectors) * Sector_Sz,
          FAT_Size       => FAT_Sectors * Sector_Sz,
          FAT_Count      => Unsigned_32 (BP.FAT_Count),
          Active_FAT     => Active,
          Is_Mirrored    => Kind /= FAT32 or else
                            (BP.Flags and Flags_No_Mirroring) = 0,
          Root_Cluster   => (if Kind = FAT32
                             then BP.Root_Entry_Cluster
                             else 0),
          Root_Offset    => (Meta - Root_Sectors) * Sector_Sz,
          Root_Entries   => Unsigned_32 (BP.Root_Entry_Count),
          Data_Offset    => Meta * Sector_Sz,
          Volume_Size    => Total * Sector_Sz,
          Free_Count     => 0,
          Free_Known     => False,
          Free_Counted   => False,
          Next_Free      => 2,
          FSInfo_Offset  => 0,
          FSInfo_Dirty   => False,
          Memo_Lock      => Synchronization.Unlocked_Semaphore,
          Chains         => [others => (0, 0, 0)],
          Next_Chain     => Chain_Positions'First,
          Listed_Ino     => 0,
          Listed_Count   => 0,
          Listed_Walk    => (0, 0, 0, 0),
          Moved_Inodes   => (null, 0, 0),
          Moved_Entries  => (null, 0, 0),
          Next_Inode     => First_Made_Inode,
          Cache_Mutex    => Synchronization.Unlocked_Mutex,
          Directories    => (null, 0, 0),
          Subdirectories => (null, 0, 0));

      --  The hints are only hints, and are taken when they make sense.
      if Kind = FAT32 and BP.FSInfo_Sector /= 0 and
         BP.FSInfo_Sector < BP.Reserved_Sectors
      then
         Devices.Read
            (Handle    => Handle,
             Offset    => Unsigned_64 (BP.FSInfo_Sector) * Sector_Sz,
             Data      => Info_Data,
             Ret_Count => Ret_Count,
             Success   => Success);
         if Success = Devices.Dev_Success                       and
            Ret_Count = Info_Data'Length                        and
            Info.Lead_Signature   = FSInfo_Lead_Signature        and
            Info.Struct_Signature = FSInfo_Struct_Signature      and
            Info.Trail_Signature  = FSInfo_Trail_Signature
         then
            Data.FSInfo_Offset := Unsigned_64 (BP.FSInfo_Sector) * Sector_Sz;
            if Info.Free_Count <= Data.Cluster_Count then
               Data.Free_Count := Info.Free_Count;
               Data.Free_Known := True;
            end if;
            if Is_Valid_Cluster (Data, Info.Next_Free) then
               Data.Next_Free := Info.Next_Free;
            end if;
         end if;
      end if;

      Data_Addr := Conv.To_Address (Conv.Object_Pointer (Data));
      Root_Ino  := Root_Inode;
   exception
      when Constraint_Error =>
         Messages.Put_Line ("exception while probing a FAT filesystem");
         Data_Addr := System.Null_Address;
         Root_Ino  := 0;
   end Probe;

   procedure Remount
      (FS            : System.Address;
       Do_Read_Only  : Boolean;
       Access_Policy : Access_Time_Policy;
       Success       : out Boolean)
   is
      pragma Unreferenced (Access_Policy);
      Data : constant FAT_Data_Acc := FAT_Data_Acc (Conv.To_Pointer (FS));
   begin
      Synchronization.Seize_Writer (Data.Mutex);
      Write_FSInfo (Data);
      Data.Is_Read_Only := Do_Read_Only or Devices.Is_Read_Only (Data.Handle);
      Synchronization.Release_Writer (Data.Mutex);
      Success := True;
   exception
      when Constraint_Error =>
         Synchronization.Release_Writer (Data.Mutex);
         Messages.Put_Line ("exception remounting a FAT filesystem");
         Success := False;
   end Remount;

   procedure Unmount (FS : in out System.Address) is
      Data : FAT_Data_Acc := FAT_Data_Acc (Conv.To_Pointer (FS));
   begin
      Synchronization.Seize_Writer (Data.Mutex);
      Write_FSInfo (Data);
      Map_Free (Data.Moved_Inodes);
      Map_Free (Data.Moved_Entries);
      Map_Free (Data.Directories);
      Map_Free (Data.Subdirectories);
      Free (Data);
      FS := System.Null_Address;
   exception
      when Constraint_Error =>
         Messages.Put_Line ("exception unmounting a FAT filesystem");
         FS := System.Null_Address;
   end Unmount;
   ----------------------------------------------------------------------------
   procedure Get_Block_Size (FS : System.Address; Size : out Unsigned_64) is
      Data : constant FAT_Data_Acc := FAT_Data_Acc (Conv.To_Pointer (FS));
   begin
      Size := Unsigned_64 (Data.Cluster_Size);
   exception
      when Constraint_Error =>
         Messages.Put_Line ("exception getting a FAT block size");
         Size := 0;
   end Get_Block_Size;

   procedure Get_Fragment_Size (FS : System.Address; Size : out Unsigned_64) is
      Data : constant FAT_Data_Acc := FAT_Data_Acc (Conv.To_Pointer (FS));
   begin
      Size := Unsigned_64 (Data.Cluster_Size);
   exception
      when Constraint_Error =>
         Messages.Put_Line ("exception getting a FAT fragment size");
         Size := 0;
   end Get_Fragment_Size;

   procedure Get_Size (FS : System.Address; Size : out Unsigned_64) is
      Data : constant FAT_Data_Acc := FAT_Data_Acc (Conv.To_Pointer (FS));
   begin
      Size := Unsigned_64 (Data.Cluster_Count);
   exception
      when Constraint_Error =>
         Messages.Put_Line ("exception getting a FAT size");
         Size := 0;
   end Get_Size;

   procedure Get_Inode_Count (FS : System.Address; Count : out Unsigned_64) is
      pragma Unreferenced (FS);
   begin
      Count := 0;
   end Get_Inode_Count;

   procedure Get_Free_Blocks
      (FS                : System.Address;
       Free_Blocks       : out Unsigned_64;
       Free_Unprivileged : out Unsigned_64)
   is
      Data    : constant FAT_Data_Acc := FAT_Data_Acc (Conv.To_Pointer (FS));
      Success : Boolean;
   begin
      Synchronization.Seize_Writer (Data.Mutex);
      if not Data.Free_Known then
         Count_Free_Clusters (Data, Success);
      end if;
      Free_Blocks := (if Data.Free_Known
                      then Unsigned_64 (Data.Free_Count)
                      else 0);
      Free_Unprivileged := Free_Blocks;
      Synchronization.Release_Writer (Data.Mutex);
   exception
      when Constraint_Error =>
         Synchronization.Release_Writer (Data.Mutex);
         Messages.Put_Line ("exception getting FAT free blocks");
         Free_Blocks       := 0;
         Free_Unprivileged := 0;
   end Get_Free_Blocks;

   procedure Get_Free_Inodes
      (FS                : System.Address;
       Free_Inodes       : out Unsigned_64;
       Free_Unprivileged : out Unsigned_64)
   is
      pragma Unreferenced (FS);
   begin
      Free_Inodes       := 0;
      Free_Unprivileged := 0;
   end Get_Free_Inodes;

   function Get_Max_Length (FS : System.Address) return Unsigned_64 is
      pragma Unreferenced (FS);
   begin
      return 255;
   end Get_Max_Length;

   function Is_Read_Only (FS : System.Address) return Boolean is
      Data : constant FAT_Data_Acc := FAT_Data_Acc (Conv.To_Pointer (FS));
   begin
      return Data.Is_Read_Only;
   exception
      when Constraint_Error =>
         return True;
   end Is_Read_Only;
   ----------------------------------------------------------------------------
   procedure Create_Node
      (FS         : System.Address;
       Parent_Ino : File_Inode_Number;
       Name       : String;
       Kind       : File_Type;
       Mode       : File_Mode;
       User       : Unsigned_32;
       Status     : out FS_Status;
       Made_Ino   : out File_Inode_Number)
   is
      pragma Unreferenced (Mode);
      Data     : constant FAT_Data_Acc := FAT_Data_Acc (Conv.To_Pointer (FS));
      Parent   : FAT_Node;
      Units    : Name_Units (1 .. Max_Name_Units);
      Count    : Natural;
      Parts    : Natural;
      Short    : String (1 .. 11);
      Has_Long : Boolean;
      Clash    : Entry_Info;
      Clashes  : Boolean;
      Slots    : Slot_Offsets;
      Ent      : Directory_Entry;
      Cluster  : Unsigned_32 := 0;
      Success  : Boolean;
      Date     : Unsigned_16;
      Day_Time : Unsigned_16;
      Tenths   : Unsigned_8;
   begin
      Made_Ino := 0;
      Synchronization.Seize_Writer (Data.Mutex);
      Forget_Listing (Data);

      if Data.Is_Read_Only then
         Status := FS_RO_Failure;
         goto Cleanup;
      elsif Kind /= File_Regular and Kind /= File_Directory then
         Status := FS_Not_Supported;
         goto Cleanup;
      end if;

      Get_Node (Data, Parent_Ino, Parent, Status);
      if Status /= FS_Success then
         goto Cleanup;
      elsif Parent.Kind /= File_Directory then
         Status := FS_Not_Directory;
         goto Cleanup;
      elsif not Can_Access_File
         (User, 0, File_Permissions, File_Directory, False, True, True)
      then
         Status := FS_Not_Allowed;
         goto Cleanup;
      end if;

      To_UTF16 (Name, Units, Count, Success);
      if not Success then
         Status := FS_Invalid_Value;
         goto Cleanup;
      end if;

      Check_Name
         (Data, Parent.Cluster, Name, 0, Short, Has_Long, Clash, Clashes,
          Status);
      if Status /= FS_Success then
         goto Cleanup;
      elsif Clashes then
         Status := FS_Exists;
         goto Cleanup;
      end if;

      Get_Now (Date, Day_Time, Tenths);
      Ent :=
         (Name               => Short,
          Attributes         => (if Kind = File_Directory
                                 then Directory_Directory
                                 else Directory_Archive),
          Case_Flags         => 0,
          Creation_Tenths    => Tenths,
          Creation_Time      => Day_Time,
          Creation_Date      => Date,
          Access_Date        => Date,
          First_Cluster_High => 0,
          Modification_Time  => Day_Time,
          Modification_Date  => Date,
          First_Cluster_Low  => 0,
          Size               => 0);
      if Kind = File_Directory then
         Make_Directory (Data, Ent, Parent.Cluster, Cluster, Status);
         if Status /= FS_Success then
            goto Cleanup;
         end if;
      end if;

      Parts := (if Has_Long
                then (Count + Long_Name_Units - 1) / Long_Name_Units
                else 0);
      Find_Free_Run (Data, Parent.Cluster, Parts + 1, Slots, Status);
      if Status = FS_Success then
         Put_Entries (Data, Slots, Parts, Ent, Units (1 .. Count), Success);
         Status := (if Success then FS_Success else FS_IO_Failure);
      end if;
      if Status /= FS_Success then
         Free_Chain (Data, Cluster, Success);
         goto Cleanup;
      end if;

      Add_Inode (Data, Slots (Parts + 1), Made_Ino);
      if Kind = File_Directory then
         Note_Directory (Data, Cluster, Slots (Parts + 1));
         Forget_Subdirectories (Data, Parent.Cluster);
         Forget_Subdirectories (Data, Cluster);
      end if;
      Touch_Directory (Data, Parent_Ino);

   <<Cleanup>>
      Synchronization.Release_Writer (Data.Mutex);
   exception
      when Constraint_Error =>
         Synchronization.Release_Writer (Data.Mutex);
         Messages.Put_Line ("exception while creating a FAT node");
         Made_Ino := 0;
         Status   := FS_IO_Failure;
   end Create_Node;

   procedure Rename
      (FS            : System.Address;
       Source_Parent : File_Inode_Number;
       Source_Name   : String;
       Target_Parent : File_Inode_Number;
       Target_Name   : String;
       Keep          : Boolean;
       User          : Unsigned_32;
       Status        : out FS_Status)
   is
      Data : constant FAT_Data_Acc := FAT_Data_Acc (Conv.To_Pointer (FS));
      Source_Dir, Target_Dir : FAT_Node;
      Source, Clash          : Entry_Info;
      Units                  : Name_Units (1 .. Max_Name_Units);
      Count, Parts           : Natural;
      Short                  : String (1 .. 11);
      Slots                  : Slot_Offsets;
      Ent, Dots              : Directory_Entry;
      Moved                  : Unsigned_32;
      Is_Dir                 : Boolean;
      Has_Long, Clashes      : Boolean;
      Found, Below, Empty    : Boolean;
      Success                : Boolean;
   begin
      Synchronization.Seize_Writer (Data.Mutex);
      Forget_Listing (Data);

      if Data.Is_Read_Only then
         Status := FS_RO_Failure;
         goto Cleanup;
      elsif Source_Name'Length = 0 or else Target_Name'Length = 0 or else
            Source_Name = "." or else Source_Name = ".."   or else
            Target_Name = "." or else Target_Name = ".."
      then
         Status := FS_Invalid_Value;
         goto Cleanup;
      end if;

      Get_Node (Data, Source_Parent, Source_Dir, Status);
      if Status = FS_Success then
         Get_Node (Data, Target_Parent, Target_Dir, Status);
      end if;
      if Status /= FS_Success then
         goto Cleanup;
      elsif Source_Dir.Kind /= File_Directory or
            Target_Dir.Kind /= File_Directory
      then
         Status := FS_Not_Directory;
         goto Cleanup;
      elsif not Can_Access_File
         (User, 0, File_Permissions, File_Directory, False, True, True)
      then
         Status := FS_Not_Allowed;
         goto Cleanup;
      end if;

      Find_Entry (Data, Source_Dir.Cluster, Source_Name, Source, Found,
                  Success);
      if not Success then
         Status := FS_IO_Failure;
         goto Cleanup;
      elsif not Found then
         Status := FS_Not_Found;
         goto Cleanup;
      elsif Source_Dir.Cluster = Target_Dir.Cluster and
            Source.Name (1 .. Source.Name_Len) = Target_Name
      then
         --  Renaming a name onto itself is asked to do nothing at all.
         Status := FS_Success;
         goto Cleanup;
      end if;

      To_UTF16 (Target_Name, Units, Count, Success);
      if not Success then
         Status := FS_Invalid_Value;
         goto Cleanup;
      end if;

      --  What only differs from the source in case is the source itself, and
      --  is skipped. Anything else in the way gets replaced.
      Check_Name
         (Data, Target_Dir.Cluster, Target_Name, Source.Offset, Short,
          Has_Long, Clash, Clashes, Status);
      if Status /= FS_Success then
         goto Cleanup;
      end if;

      Is_Dir := Get_Type (Source.Ent.Attributes) = File_Directory;
      Moved  := First_Cluster (Data, Source.Ent);
      if Clashes then
         if Keep then
            Status := FS_Exists;
            goto Cleanup;
         elsif Get_Type (Clash.Ent.Attributes) = File_Directory then
            if not Is_Dir then
               Status := FS_Is_Directory;
               goto Cleanup;
            end if;
            Is_Empty
               (Data, First_Cluster (Data, Clash.Ent), Empty, Success);
            if not Success then
               Status := FS_IO_Failure;
               goto Cleanup;
            elsif not Empty then
               Status := FS_Not_Empty;
               goto Cleanup;
            end if;
         elsif Is_Dir then
            Status := FS_Not_Directory;
            goto Cleanup;
         end if;
      end if;

      --  A directory cannot be moved under itself, as it would leave the
      --  tree and end up its own ancestor.
      if Is_Dir and Source_Dir.Cluster /= Target_Dir.Cluster then
         Is_Under (Data, Target_Dir.Cluster, Moved, Below, Success);
         if not Success then
            Status := FS_IO_Failure;
            goto Cleanup;
         elsif Below then
            Status := FS_Invalid_Value;
            goto Cleanup;
         end if;
      end if;

      --  The new name goes in first, and only then do the old one and what
      --  is in the way go, so that a new name that finds no room changes
      --  nothing.
      Ent      := Source.Ent;
      Ent.Name := Short;
      Ent.Case_Flags := 0;
      if not Is_Dir then
         Ent.Attributes := Ent.Attributes or Directory_Archive;
      end if;
      Parts := (if Has_Long
                then (Count + Long_Name_Units - 1) / Long_Name_Units
                else 0);
      Find_Free_Run (Data, Target_Dir.Cluster, Parts + 1, Slots, Status);
      if Status /= FS_Success then
         goto Cleanup;
      end if;
      Put_Entries (Data, Slots, Parts, Ent, Units (1 .. Count), Success);
      if not Success then
         Status := FS_IO_Failure;
         goto Cleanup;
      end if;

      Move_Inode (Data, Source.Offset, Slots (Parts + 1));
      if Is_Dir then
         Note_Directory (Data, Moved, Slots (Parts + 1));
         Forget_Subdirectories (Data, Source_Dir.Cluster);
         Forget_Subdirectories (Data, Target_Dir.Cluster);
      end if;

      if Clashes then
         Delete_Entries (Data, Clash, Success);
         Drop_Inode (Data, Clash.Offset);
         if Get_Type (Clash.Ent.Attributes) = File_Directory then
            Note_Directory (Data, First_Cluster (Data, Clash.Ent), 0);
            Forget_Subdirectories (Data, First_Cluster (Data, Clash.Ent));
         end if;
         if Success then
            Free_Chain (Data, First_Cluster (Data, Clash.Ent), Success);
         end if;
         if not Success then
            Status := FS_IO_Failure;
            goto Cleanup;
         end if;
      end if;

      Delete_Entries (Data, Source, Success);
      if not Success then
         Status := FS_IO_Failure;
         goto Cleanup;
      end if;

      --  A directory that changed parent points at the wrong one through its
      --  '..' entry.
      if Is_Dir and Source_Dir.Cluster /= Target_Dir.Cluster then
         Read_Entry
            (Data, Cluster_Offset (Data, Moved) + Entry_Size, Dots, Success);
         if Success and then Dots.Name = "..         " then
            Dots := Set_First_Cluster (Data, Dots, Target_Dir.Cluster);
            Write_Entry
               (Data, Cluster_Offset (Data, Moved) + Entry_Size, Dots,
                Success);
         end if;
         if not Success then
            Status := FS_IO_Failure;
            goto Cleanup;
         end if;
      end if;

      Touch_Directory (Data, Source_Parent);
      if Target_Parent /= Source_Parent then
         Touch_Directory (Data, Target_Parent);
      end if;
      Status := FS_Success;

   <<Cleanup>>
      Synchronization.Release_Writer (Data.Mutex);
   exception
      when Constraint_Error =>
         Synchronization.Release_Writer (Data.Mutex);
         Messages.Put_Line ("exception while renaming a FAT node");
         Status := FS_IO_Failure;
   end Rename;

   procedure Unlink
      (FS      : System.Address;
       Parent  : File_Inode_Number;
       Name    : String;
       User    : Unsigned_32;
       Do_Dirs : Boolean;
       Status  : out FS_Status)
   is
      Data : constant FAT_Data_Acc := FAT_Data_Acc (Conv.To_Pointer (FS));
      Dir     : FAT_Node;
      Info    : Entry_Info;
      Found   : Boolean;
      Empty   : Boolean;
      Success : Boolean;
   begin
      Synchronization.Seize_Writer (Data.Mutex);
      Forget_Listing (Data);

      if Data.Is_Read_Only then
         Status := FS_RO_Failure;
         goto Cleanup;
      elsif Name'Length = 0 or else Name = "." or else Name = ".." then
         Status := FS_Invalid_Value;
         goto Cleanup;
      end if;

      Get_Node (Data, Parent, Dir, Status);
      if Status /= FS_Success then
         goto Cleanup;
      elsif Dir.Kind /= File_Directory then
         Status := FS_Not_Directory;
         goto Cleanup;
      elsif not Can_Access_File
         (User, 0, File_Permissions, File_Directory, False, True, True)
      then
         Status := FS_Not_Allowed;
         goto Cleanup;
      end if;

      Find_Entry (Data, Dir.Cluster, Name, Info, Found, Success);
      if not Success then
         Status := FS_IO_Failure;
         goto Cleanup;
      elsif not Found then
         Status := FS_Not_Found;
         goto Cleanup;
      end if;

      if Get_Type (Info.Ent.Attributes) = File_Directory then
         if not Do_Dirs then
            Status := FS_Is_Directory;
            goto Cleanup;
         end if;
         Is_Empty (Data, First_Cluster (Data, Info.Ent), Empty, Success);
         if not Success then
            Status := FS_IO_Failure;
            goto Cleanup;
         elsif not Empty then
            Status := FS_Not_Empty;
            goto Cleanup;
         end if;
      elsif Do_Dirs then
         Status := FS_Not_Directory;
         goto Cleanup;
      end if;

      --  The clusters go only after nothing points at them anymore.
      Delete_Entries (Data, Info, Success);
      Drop_Inode (Data, Info.Offset);
      if Get_Type (Info.Ent.Attributes) = File_Directory then
         Note_Directory (Data, First_Cluster (Data, Info.Ent), 0);
         Forget_Subdirectories (Data, Dir.Cluster);
         Forget_Subdirectories (Data, First_Cluster (Data, Info.Ent));
      end if;
      if Success then
         Free_Chain (Data, First_Cluster (Data, Info.Ent), Success);
      end if;
      Touch_Directory (Data, Parent);
      Status := (if Success then FS_Success else FS_IO_Failure);

   <<Cleanup>>
      Synchronization.Release_Writer (Data.Mutex);
   exception
      when Constraint_Error =>
         Synchronization.Release_Writer (Data.Mutex);
         Messages.Put_Line ("exception while unlinking a FAT node");
         Status := FS_IO_Failure;
   end Unlink;

   procedure Lookup
      (FS_Data : System.Address;
       Ino     : File_Inode_Number;
       Name    : String;
       Target  : out File_Inode_Number;
       Success : out FS_Status)
   is
      FS : constant FAT_Data_Acc := FAT_Data_Acc (Conv.To_Pointer (FS_Data));
      Node  : FAT_Node;
      Info  : Entry_Info;
      Found : Boolean;
      Succ  : Boolean;
   begin
      Target := 0;
      Synchronization.Seize_Reader (FS.Mutex);

      Get_Node (FS, Ino, Node, Success);
      if Success /= FS_Success then
         goto Cleanup;
      elsif Node.Kind /= File_Directory then
         Success := FS_Not_Directory;
         goto Cleanup;
      end if;

      --  The root has no dot entries, as Read_Entries makes them up.
      if Ino = Root_Inode and (Name = "." or Name = "..") then
         Target := Root_Inode;
         goto Cleanup;
      end if;

      Find_Entry (FS, Node.Cluster, Name, Info, Found, Succ);
      if not Succ then
         Success := FS_IO_Failure;
      elsif not Found then
         Success := FS_Not_Found;
      else
         Entry_Inode (FS, Ino, Info, Target);
      end if;

   <<Cleanup>>
      Synchronization.Release_Reader (FS.Mutex);
   exception
      when Constraint_Error =>
         Synchronization.Release_Reader (FS.Mutex);
         Messages.Put_Line ("exception while looking up a FAT name");
         Target  := 0;
         Success := FS_IO_Failure;
   end Lookup;

   procedure Read_Entries
      (FS_Data   : System.Address;
       Ino       : File_Inode_Number;
       Offset    : Natural;
       Entities  : out Directory_Entities;
       Ret_Count : out Natural;
       Success   : out FS_Status)
   is
      FS : constant FAT_Data_Acc := FAT_Data_Acc (Conv.To_Pointer (FS_Data));
      Node   : FAT_Node;
      Walk   : Directory_Walk;
      Info   : Entry_Info;
      Count  : Natural := 0;
      Index  : Natural;
      Found  : Boolean;
      Succ   : Boolean;
      Target : File_Inode_Number;
   begin
      Entities  := [others => (0, [others => ' '], 0, File_Regular)];
      Ret_Count := 0;
      Synchronization.Seize_Reader (FS.Mutex);

      Get_Node (FS, Ino, Node, Success);
      if Success /= FS_Success then
         goto Cleanup;
      elsif Node.Kind /= File_Directory then
         Success := FS_Not_Directory;
         goto Cleanup;
      end if;

      --  The root has no entries for itself and its parent, so make them up.
      if Ino = Root_Inode then
         for Dots in 1 .. 2 loop
            exit when Ret_Count = Entities'Length;
            if Count >= Offset then
               Index := Entities'First + Ret_Count;
               Entities (Index).Inode_Number := Root_Inode;
               Entities (Index).Name_Buffer (1 .. Dots) := [others => '.'];
               Entities (Index).Name_Len := Dots;
               Entities (Index).Type_Of_File := File_Directory;
               Ret_Count := Ret_Count + 1;
            end if;
            Count := Count + 1;
         end loop;
      end if;

      Start_Walk (FS, Node.Cluster, Walk);
      Synchronization.Seize (FS.Memo_Lock);
      if FS.Listed_Ino = Ino and FS.Listed_Count = Offset and Offset >= Count
      then
         Walk  := FS.Listed_Walk;
         Count := Offset;
      end if;
      Synchronization.Release (FS.Memo_Lock);

      while Ret_Count < Entities'Length loop
         Next_Entry (FS, Walk, Info, Found, Succ);
         if not Succ then
            Success := FS_IO_Failure;
            goto Cleanup;
         end if;
         exit when not Found;

         if Count >= Offset then
            Entry_Inode (FS, Ino, Info, Target);
            Index := Entities'First + Ret_Count;
            Entities (Index).Inode_Number := Unsigned_64 (Target);
            Entities (Index).Name_Buffer (1 .. Info.Name_Len) :=
               Info.Name (1 .. Info.Name_Len);
            Entities (Index).Name_Len := Info.Name_Len;
            Entities (Index).Type_Of_File := Get_Type (Info.Ent.Attributes);
            Ret_Count := Ret_Count + 1;
         end if;
         Count := Count + 1;
      end loop;

      Synchronization.Seize (FS.Memo_Lock);
      FS.Listed_Ino   := Ino;
      FS.Listed_Count := Count;
      FS.Listed_Walk  := Walk;
      Synchronization.Release (FS.Memo_Lock);

   <<Cleanup>>
      Synchronization.Release_Reader (FS.Mutex);
   exception
      when Constraint_Error =>
         Synchronization.Release_Reader (FS.Mutex);
         Messages.Put_Line ("exception while reading FAT entries");
         Ret_Count := 0;
         Success   := FS_IO_Failure;
   end Read_Entries;

   procedure Read
      (FS_Data   : System.Address;
       Ino       : File_Inode_Number;
       Offset    : Unsigned_64;
       Data      : out Operation_Data;
       Ret_Count : out Natural;
       Success   : out FS_Status)
   is
      FS : constant FAT_Data_Acc := FAT_Data_Acc (Conv.To_Pointer (FS_Data));
      Cluster_Sz : Unsigned_64;
      Node       : FAT_Node;
      Cluster    : Unsigned_32;
      Index      : Unsigned_32;
      Reached    : Unsigned_32;
      Final      : Natural;
      Step       : Natural;
      Position   : Unsigned_64;
      In_Cluster : Unsigned_64;
      Discard    : Natural;
      Succ       : Boolean;
      Dev_Succ   : Devices.Dev_Status;
   begin
      Data      := [others => 0];
      Ret_Count := 0;
      Synchronization.Seize_Reader (FS.Mutex);
      Cluster_Sz := Unsigned_64 (FS.Cluster_Size);

      Get_Node (FS, Ino, Node, Success);
      if Success /= FS_Success then
         goto Cleanup;
      elsif Node.Kind = File_Directory then
         Success := FS_Is_Directory;
         goto Cleanup;
      elsif Offset >= Unsigned_64 (Node.Size) then
         goto Cleanup;
      end if;

      Final := Natural (Unsigned_64'Min
         (Unsigned_64 (Data'Length), Unsigned_64 (Node.Size) - Offset));

      while Ret_Count < Final loop
         Position   := Offset + Unsigned_64 (Ret_Count);
         In_Cluster := Position mod Cluster_Sz;
         Index      := Unsigned_32 (Position / Cluster_Sz);
         Walk_Chain (FS, Node.Cluster, Index, Cluster, Reached, Succ);
         if not Succ or Reached /= Index then
            Success := FS_IO_Failure;
            goto Cleanup;
         end if;

         Step := Natural (Unsigned_64'Min
            (Unsigned_64 (Final - Ret_Count), Cluster_Sz - In_Cluster));
         Devices.Read
            (Handle    => FS.Handle,
             Offset    => Cluster_Offset (FS, Cluster) + In_Cluster,
             Data      => Data (Data'First + Ret_Count ..
                                Data'First + Ret_Count + Step - 1),
             Ret_Count => Discard,
             Success   => Dev_Succ);
         if Dev_Succ /= Devices.Dev_Success or Discard /= Step then
            Success := FS_IO_Failure;
            goto Cleanup;
         end if;
         Ret_Count := Ret_Count + Step;
      end loop;

   <<Cleanup>>
      Synchronization.Release_Reader (FS.Mutex);
   exception
      when Constraint_Error =>
         Synchronization.Release_Reader (FS.Mutex);
         Messages.Put_Line ("exception while reading a FAT file");
         Ret_Count := 0;
         Success   := FS_IO_Failure;
   end Read;

   procedure Write
      (FS_Data   : System.Address;
       Ino       : File_Inode_Number;
       Offset    : Unsigned_64;
       Data      : Operation_Data;
       Ret_Count : out Natural;
       Success   : out FS_Status)
   is
      FS : constant FAT_Data_Acc := FAT_Data_Acc (Conv.To_Pointer (FS_Data));
      Node     : FAT_Node;
      First    : Unsigned_32;
      Old_Size : Unsigned_64;
      New_Size : Unsigned_64;
      Length   : Natural;
      Filled   : Unsigned_64;
      Date     : Unsigned_16;
      Day_Time : Unsigned_16;
      Tenths   : Unsigned_8;
      Succ     : Boolean;
   begin
      Ret_Count := 0;
      Synchronization.Seize_Writer (FS.Mutex);

      if FS.Is_Read_Only then
         Success := FS_RO_Failure;
         goto Cleanup;
      end if;

      Get_Node (FS, Ino, Node, Success);
      if Success /= FS_Success then
         goto Cleanup;
      elsif Node.Kind = File_Directory then
         Success := FS_Is_Directory;
         goto Cleanup;
      elsif Data'Length = 0 then
         goto Cleanup;
      elsif Offset >= Max_File_Size then
         Success := FS_Full;
         goto Cleanup;
      end if;

      --  Whatever does not fit in the largest a file can be is left out.
      Length := Natural (Unsigned_64'Min
         (Unsigned_64 (Data'Length), Max_File_Size - Offset));
      First    := Node.Cluster;
      Old_Size := Unsigned_64 (Node.Size);
      New_Size := Old_Size;

      --  The file only grows if something of the data makes it in.
      if Offset > Old_Size then
         Zero_Data (FS, First, Old_Size, Offset - Old_Size, Filled, Success);
         if Success = FS_Success and Filled /= Offset - Old_Size then
            Success := FS_Full;
         end if;
      end if;
      if Success = FS_Success then
         Write_Data
            (FS, First, Offset, Data (Data'First .. Data'First + Length - 1),
             Ret_Count, Success);
         if Ret_Count /= 0 then
            New_Size := Unsigned_64'Max
               (Old_Size, Offset + Unsigned_64 (Ret_Count));
         end if;
      end if;

      --  What was taken but did not end up used goes back, so that the
      --  chain is not longer than the size says.
      if Success /= FS_Success then
         Fit_Chain (FS, First, New_Size, Succ);
         if New_Size = 0 then
            First := 0;
         end if;
      end if;

      if New_Size /= Old_Size or Ret_Count /= 0 then
         Get_Now (Date, Day_Time, Tenths);
         Node.Ent := Set_First_Cluster (FS, Node.Ent, First);
         Node.Ent.Size              := Unsigned_32 (New_Size);
         Node.Ent.Attributes        := Node.Ent.Attributes or
                                       Directory_Archive;
         Node.Ent.Modification_Date := Date;
         Node.Ent.Modification_Time := Day_Time;
         Node.Ent.Access_Date       := Date;
         Write_Entry (FS, Node.Offset, Node.Ent, Succ);
         if not Succ then
            Success := FS_IO_Failure;
         end if;
      end if;

   <<Cleanup>>
      Synchronization.Release_Writer (FS.Mutex);
   exception
      when Constraint_Error =>
         Synchronization.Release_Writer (FS.Mutex);
         Messages.Put_Line ("exception while writing a FAT file");
         Ret_Count := 0;
         Success   := FS_IO_Failure;
   end Write;

   procedure Stat
      (Data    : System.Address;
       Ino     : File_Inode_Number;
       S       : out File_Stat;
       Success : out FS_Status)
   is
      FS : constant FAT_Data_Acc := FAT_Data_Acc (Conv.To_Pointer (Data));
      Cluster_Sz : Unsigned_64;
      Node     : FAT_Node;
      Modified : Unsigned_64;
      Born     : Unsigned_64;
      Extra    : Unsigned_64 := 0;
      Inside   : Natural     := 0;
      Succ     : Boolean;
   begin
      Cluster_Sz := Unsigned_64 (FS.Cluster_Size);
      S := (Unique_Identifier => Ino,
            Type_Of_File      => File_Directory,
            Mode              => File_Permissions,
            UID               => 0,
            GID               => 0,
            Hard_Link_Count   => 1,
            Byte_Size         => 0,
            IO_Block_Size     => Natural (Cluster_Sz),
            IO_Block_Count    => 0,
            Change_Time       => (0, 0),
            Modification_Time => (0, 0),
            Access_Time       => (0, 0),
            Birth_Time        => (0, 0));

      --  A directory is linked to by its name, its own '.', and the '..' of
      --  each directory in it.
      Synchronization.Seize_Reader (FS.Mutex);
      Get_Node (FS, Ino, Node, Success);
      if Success = FS_Success and Node.Kind = File_Directory then
         Count_Subdirectories (FS, Node.Cluster, Inside, Succ);
         if Succ then
            S.Hard_Link_Count := Inside + 2;
         else
            Success := FS_IO_Failure;
         end if;
      end if;
      Synchronization.Release_Reader (FS.Mutex);

      --  The root has no entry, so it has no times to speak of either.
      if Success /= FS_Success or Ino = Root_Inode then
         return;
      end if;

      --  The creation time takes hundredths of a second, up to a second
      --  and 99 hundredths.
      Modified := To_Epoch (Node.Ent.Modification_Date,
                            Node.Ent.Modification_Time);
      Born     := To_Epoch (Node.Ent.Creation_Date, Node.Ent.Creation_Time);
      if Born /= 0 and Node.Ent.Creation_Tenths < 200 then
         Born  := Born + Unsigned_64 (Node.Ent.Creation_Tenths / 100);
         Extra := Unsigned_64 (Node.Ent.Creation_Tenths mod 100) * 10_000_000;
      end if;

      if Node.Kind /= File_Directory and
         (Node.Ent.Attributes and Directory_Read_Only) /= 0
      then
         S.Mode := File_Permissions and not Write_Permissions;
      end if;
      S.Type_Of_File      := Node.Kind;
      S.Byte_Size         := Unsigned_64 (Node.Size);
      S.IO_Block_Count    := (Unsigned_64 (Node.Size) + Cluster_Sz - 1) /
                             Cluster_Sz * (Cluster_Sz / 512);
      S.Modification_Time := (Modified, 0);
      S.Change_Time       := (Modified, 0);
      S.Access_Time       := (To_Epoch (Node.Ent.Access_Date, 0), 0);
      S.Birth_Time        := (Born, Extra);
   exception
      when Constraint_Error =>
         Messages.Put_Line ("exception while doing a FAT stat");
         Success := FS_IO_Failure;
   end Stat;

   procedure Truncate
      (Data     : System.Address;
       Ino      : File_Inode_Number;
       New_Size : Unsigned_64;
       Status   : out FS_Status)
   is
      FS : constant FAT_Data_Acc := FAT_Data_Acc (Conv.To_Pointer (Data));
      Node     : FAT_Node;
      First    : Unsigned_32;
      Size     : Unsigned_64;
      Filled   : Unsigned_64;
      Date     : Unsigned_16;
      Day_Time : Unsigned_16;
      Tenths   : Unsigned_8;
      Success  : Boolean;
   begin
      Synchronization.Seize_Writer (FS.Mutex);

      if FS.Is_Read_Only then
         Status := FS_RO_Failure;
         goto Cleanup;
      end if;

      Get_Node (FS, Ino, Node, Status);
      if Status /= FS_Success then
         goto Cleanup;
      elsif Node.Kind = File_Directory then
         Status := FS_Is_Directory;
         goto Cleanup;
      elsif New_Size > Max_File_Size then
         Status := FS_Full;
         goto Cleanup;
      end if;

      First := Node.Cluster;
      Size  := Unsigned_64 (Node.Size);
      if New_Size > Size then
         Zero_Data (FS, First, Size, New_Size - Size, Filled, Status);
         if Status /= FS_Success or Filled /= New_Size - Size then
            Fit_Chain (FS, First, Size, Success);
            Status := (if Status = FS_Success then FS_Full else Status);
            goto Cleanup;
         end if;
      elsif New_Size = Size then
         goto Cleanup;
      end if;

      --  A shrunk file is written down before what it no longer has goes.
      Get_Now (Date, Day_Time, Tenths);
      Node.Ent := Set_First_Cluster
         (FS, Node.Ent, (if New_Size = 0 then 0 else First));
      Node.Ent.Size              := Unsigned_32 (New_Size);
      Node.Ent.Attributes        := Node.Ent.Attributes or Directory_Archive;
      Node.Ent.Modification_Date := Date;
      Node.Ent.Modification_Time := Day_Time;
      Node.Ent.Access_Date       := Date;
      Write_Entry (FS, Node.Offset, Node.Ent, Success);
      if Success and New_Size < Size then
         Fit_Chain (FS, First, New_Size, Success);
      end if;
      Status := (if Success then FS_Success else FS_IO_Failure);

   <<Cleanup>>
      Synchronization.Release_Writer (FS.Mutex);
   exception
      when Constraint_Error =>
         Synchronization.Release_Writer (FS.Mutex);
         Messages.Put_Line ("exception while truncating a FAT file");
         Status := FS_IO_Failure;
   end Truncate;

   procedure Change_Mode
      (Data   : System.Address;
       Ino    : File_Inode_Number;
       Mode   : File_Mode;
       Status : out FS_Status)
   is
      FS : constant FAT_Data_Acc := FAT_Data_Acc (Conv.To_Pointer (Data));
      Node    : FAT_Node;
      Attrs   : Unsigned_8;
      Success : Boolean;
   begin
      Synchronization.Seize_Writer (FS.Mutex);

      if FS.Is_Read_Only then
         Status := FS_RO_Failure;
         goto Cleanup;
      end if;

      --  Only whether a file can be written is kept, and only for files.
      Get_Node (FS, Ino, Node, Status);
      if Status /= FS_Success or Node.Kind = File_Directory then
         goto Cleanup;
      end if;

      Attrs := Node.Ent.Attributes and not Directory_Read_Only;
      if (Mode and Write_Permissions) = 0 then
         Attrs := Attrs or Directory_Read_Only;
      end if;
      if Attrs /= Node.Ent.Attributes then
         Node.Ent.Attributes := Attrs;
         Write_Entry (FS, Node.Offset, Node.Ent, Success);
         Status := (if Success then FS_Success else FS_IO_Failure);
      end if;

   <<Cleanup>>
      Synchronization.Release_Writer (FS.Mutex);
   exception
      when Constraint_Error =>
         Synchronization.Release_Writer (FS.Mutex);
         Messages.Put_Line ("exception while changing a FAT mode");
         Status := FS_IO_Failure;
   end Change_Mode;

   procedure Change_Owner
      (Data   : System.Address;
       Ino    : File_Inode_Number;
       Owner  : Unsigned_32;
       Group  : Unsigned_32;
       Status : out FS_Status)
   is
      pragma Unreferenced (Ino);
      FS : constant FAT_Data_Acc := FAT_Data_Acc (Conv.To_Pointer (Data));
   begin
      --  Everything belongs to root, as there is nowhere to say otherwise.
      if FS.Is_Read_Only then
         Status := FS_RO_Failure;
      elsif (Owner = 0 or Owner = Unsigned_32'Last) and
            (Group = 0 or Group = Unsigned_32'Last)
      then
         Status := FS_Success;
      else
         Status := FS_Not_Allowed;
      end if;
   exception
      when Constraint_Error =>
         Messages.Put_Line ("exception while changing a FAT owner");
         Status := FS_IO_Failure;
   end Change_Owner;

   procedure Change_Access_Times
      (Data               : System.Address;
       Ino                : File_Inode_Number;
       Access_Seconds     : Unsigned_64;
       Access_Nanoseconds : Unsigned_64;
       Modify_Seconds     : Unsigned_64;
       Modify_Nanoseconds : Unsigned_64;
       Status             : out FS_Status)
   is
      pragma Unreferenced (Access_Nanoseconds);
      pragma Unreferenced (Modify_Nanoseconds);

      FS : constant FAT_Data_Acc := FAT_Data_Acc (Conv.To_Pointer (Data));
      Node     : FAT_Node;
      Day_Time : Unsigned_16;
      Success  : Boolean;
   begin
      Synchronization.Seize_Writer (FS.Mutex);

      if FS.Is_Read_Only then
         Status := FS_RO_Failure;
         goto Cleanup;
      end if;

      --  The root has no entry to keep times in, and access is a date.
      Get_Node (FS, Ino, Node, Status);
      if Status /= FS_Success or Ino = Root_Inode then
         goto Cleanup;
      end if;

      From_Epoch (Access_Seconds, Node.Ent.Access_Date, Day_Time);
      From_Epoch
         (Modify_Seconds, Node.Ent.Modification_Date,
          Node.Ent.Modification_Time);
      Write_Entry (FS, Node.Offset, Node.Ent, Success);
      Status := (if Success then FS_Success else FS_IO_Failure);

   <<Cleanup>>
      Synchronization.Release_Writer (FS.Mutex);
   exception
      when Constraint_Error =>
         Synchronization.Release_Writer (FS.Mutex);
         Messages.Put_Line ("exception while changing FAT times");
         Status := FS_IO_Failure;
   end Change_Access_Times;

   procedure Synchronize (Data : System.Address; Status : out FS_Status) is
      FS : constant FAT_Data_Acc := FAT_Data_Acc (Conv.To_Pointer (Data));
      Success : Boolean;
   begin
      Synchronization.Seize_Writer (FS.Mutex);
      Write_FSInfo (FS);
      Devices.Synchronize (FS.Handle, Success);
      Status := (if Success then FS_Success else FS_IO_Failure);
      Synchronization.Release_Writer (FS.Mutex);
   exception
      when Constraint_Error =>
         Synchronization.Release_Writer (FS.Mutex);
         Messages.Put_Line ("exception while doing a FAT sync");
         Status := FS_IO_Failure;
   end Synchronize;

   procedure Synchronize
      (Data      : System.Address;
       Ino       : File_Inode_Number;
       Data_Only : Boolean;
       Status    : out FS_Status)
   is
      pragma Unreferenced (Ino);
      pragma Unreferenced (Data_Only);
   begin
      --  Where the data of a file is can only be told by walking it, so all
      --  of it goes instead.
      Synchronize (Data, Status);
   end Synchronize;
   ----------------------------------------------------------------------------
   procedure Get_Node
      (Data   : not null FAT_Data_Acc;
       Ino    : File_Inode_Number;
       Node   : out FAT_Node;
       Status : out FS_Status)
   is
      Start   : constant Unsigned_64 := (if Data.Kind = FAT32
                                         then Data.Data_Offset
                                         else Data.Root_Offset);
      Offset  : Unsigned_64;
      Success : Boolean;
   begin
      Node := (Empty_Entry, 0, File_Directory, 0, 0);
      if Ino = Root_Inode then
         Status := FS_Success;
         return;
      end if;

      Offset := Get_Offset (Data, Ino);
      if Offset = 0 then
         Status := FS_Not_Found;
         return;
      elsif Offset < Start or else Offset >= Data.Volume_Size or else
            (Offset and (Entry_Size - 1)) /= 0
      then
         Status := FS_Invalid_Value;
         return;
      end if;

      --  An entry that is gone was there when its inode was handed out.
      Node.Offset := Offset;
      Read_Entry (Data, Offset, Node.Ent, Success);
      if not Success then
         Status := FS_IO_Failure;
         return;
      elsif Node.Ent.Name (1) = End_Marker  or
            Node.Ent.Name (1) = Free_Marker or
            (Node.Ent.Attributes and Directory_Volume_ID) /= 0
      then
         Status := FS_Not_Found;
         return;
      end if;

      --  A '..' points at the root with a 0, but also by its cluster on
      --  FAT32 at times.
      Node.Kind    := Get_Type (Node.Ent.Attributes);
      Node.Cluster := First_Cluster (Data, Node.Ent);
      if Node.Kind = File_Directory then
         if Node.Cluster = Data.Root_Cluster then
            Node.Cluster := 0;
         end if;
         if Node.Cluster = 0 and not Is_Dot_Entry (Node.Ent) then
            Status := FS_IO_Failure;
            return;
         end if;
      else
         Node.Size := Node.Ent.Size;
      end if;

      if Node.Cluster /= 0 and not Is_Valid_Cluster (Data, Node.Cluster) then
         Status := FS_IO_Failure;
      else
         Status := FS_Success;
      end if;
   end Get_Node;

   procedure Entry_Inode
      (Data      : not null FAT_Data_Acc;
       Directory : File_Inode_Number;
       Info      : Entry_Info;
       Ino       : out File_Inode_Number)
   is
      Parent  : Unsigned_32;
      Offset  : Unsigned_64;
      Success : Boolean;
   begin
      if Info.Ent.Name = ".          " then
         Ino := Directory;
         return;
      elsif Info.Ent.Name = "..         " then
         Parent := First_Cluster (Data, Info.Ent);
         if Parent = 0 or Parent = Data.Root_Cluster then
            Ino := Root_Inode;
            return;
         end if;

         --  A parent that cannot be found is left to go by its own '..'.
         Find_Directory (Data, Parent, Offset, Success);
         if Success then
            Ino := Get_Inode (Data, Offset);
            return;
         end if;
      end if;
      Ino := Get_Inode (Data, Info.Offset);
   end Entry_Inode;

   procedure Find_Directory
      (Data    : not null FAT_Data_Acc;
       Cluster : Unsigned_32;
       Offset  : out Unsigned_64;
       Success : out Boolean)
   is
      Walk   : Directory_Walk;
      Info   : Entry_Info;
      Ent    : Directory_Entry;
      Found  : Boolean;
      Parent : Unsigned_32;
   begin
      Synchronization.Seize (Data.Cache_Mutex);
      Map_Get (Data.Directories, Unsigned_64 (Cluster), Offset, Found);
      Synchronization.Release (Data.Cache_Mutex);

      --  What the cache says is only taken if the entry is still there.
      if Found then
         Read_Entry (Data, Offset, Ent, Success);
         if Success and then Ent.Name (1) /= End_Marker and then
            Ent.Name (1) /= Free_Marker and then
            Get_Type (Ent.Attributes) = File_Directory and then
            not Is_Dot_Entry (Ent) and then
            First_Cluster (Data, Ent) = Cluster
         then
            return;
         end if;
      end if;

      --  The parent is the one the '..' of the directory names, and all of
      --  the directories found looking through it are noted down.
      Offset  := 0;
      Success := Is_Valid_Cluster (Data, Cluster);
      if Success then
         Read_Entry (Data, Cluster_Offset (Data, Cluster) + Entry_Size, Ent,
                     Success);
      end if;
      if not Success or else Ent.Name /= "..         " then
         Success := False;
         return;
      end if;
      Parent := First_Cluster (Data, Ent);
      if Parent = Data.Root_Cluster then
         Parent := 0;
      elsif Parent /= 0 and not Is_Valid_Cluster (Data, Parent) then
         Success := False;
         return;
      end if;

      Start_Walk (Data, Parent, Walk);
      loop
         Next_Entry (Data, Walk, Info, Found, Success);
         exit when not Success or not Found;
         if Get_Type (Info.Ent.Attributes) = File_Directory and
            not Is_Dot_Entry (Info.Ent)
         then
            Note_Directory (Data, First_Cluster (Data, Info.Ent), Info.Offset);
            if First_Cluster (Data, Info.Ent) = Cluster then
               Offset := Info.Offset;
            end if;
         end if;
      end loop;
      Success := Success and Offset /= 0;
   end Find_Directory;

   procedure Note_Directory
      (Data    : not null FAT_Data_Acc;
       Cluster : Unsigned_32;
       Offset  : Unsigned_64)
   is
   begin
      Synchronization.Seize (Data.Cache_Mutex);
      if Offset = 0 then
         Map_Remove (Data.Directories, Unsigned_64 (Cluster));
      elsif Cluster /= 0 then
         Map_Set (Data.Directories, Unsigned_64 (Cluster), Offset);
      end if;
      Synchronization.Release (Data.Cache_Mutex);
   end Note_Directory;

   procedure Count_Subdirectories
      (Data      : not null FAT_Data_Acc;
       Directory : Unsigned_32;
       Count     : out Natural;
       Success   : out Boolean)
   is
      Value : Unsigned_64;
      Found : Boolean;
      Walk  : Directory_Walk;
      Info  : Entry_Info;
   begin
      Synchronization.Seize (Data.Cache_Mutex);
      Map_Get (Data.Subdirectories, Directory_Key (Directory), Value, Found);
      Synchronization.Release (Data.Cache_Mutex);
      if Found then
         Count   := Natural (Value);
         Success := True;
         return;
      end if;

      Count := 0;
      Start_Walk (Data, Directory, Walk);
      loop
         Next_Entry (Data, Walk, Info, Found, Success);
         exit when not Success or not Found;
         if Get_Type (Info.Ent.Attributes) = File_Directory and
            not Is_Dot_Entry (Info.Ent)
         then
            Count := Count + 1;
         end if;
      end loop;

      if Success then
         Synchronization.Seize (Data.Cache_Mutex);
         Map_Set
            (Data.Subdirectories, Directory_Key (Directory),
             Unsigned_64 (Count));
         Synchronization.Release (Data.Cache_Mutex);
      end if;
   exception
      when Constraint_Error =>
         Messages.Put_Line ("exception while counting FAT directories");
         Count   := 0;
         Success := False;
   end Count_Subdirectories;

   procedure Forget_Subdirectories
      (Data      : not null FAT_Data_Acc;
       Directory : Unsigned_32)
   is
   begin
      Synchronization.Seize (Data.Cache_Mutex);
      Map_Remove (Data.Subdirectories, Directory_Key (Directory));
      Synchronization.Release (Data.Cache_Mutex);
   end Forget_Subdirectories;

   function Get_Inode
      (Data   : not null FAT_Data_Acc;
       Offset : Unsigned_64) return File_Inode_Number
   is
      Ino   : Unsigned_64;
      Found : Boolean;
   begin
      Map_Get (Data.Moved_Entries, Offset, Ino, Found);
      return File_Inode_Number (if Found then Ino else Offset);
   end Get_Inode;

   function Get_Offset
      (Data : not null FAT_Data_Acc;
       Ino  : File_Inode_Number) return Unsigned_64
   is
      Offset : Unsigned_64;
      Found  : Boolean;
   begin
      Map_Get (Data.Moved_Inodes, Unsigned_64 (Ino), Offset, Found);
      if Found then
         return Offset;
      end if;

      --  An entry that goes by another number is not named by its offset,
      --  and a number that was made up is gone with its entry.
      Map_Get (Data.Moved_Entries, Unsigned_64 (Ino), Offset, Found);
      return (if Found or Ino >= First_Made_Inode then 0
              else Unsigned_64 (Ino));
   end Get_Offset;

   procedure Add_Inode
      (Data   : not null FAT_Data_Acc;
       Offset : Unsigned_64;
       Ino    : out File_Inode_Number)
   is
      Unused : Unsigned_64;
      Taken  : Boolean;
   begin
      Drop_Inode (Data, Offset);
      Map_Get (Data.Moved_Inodes, Offset, Unused, Taken);
      if Taken then
         Ino := File_Inode_Number (Data.Next_Inode);
         Data.Next_Inode := Data.Next_Inode + 1;
         Map_Set (Data.Moved_Inodes, Unsigned_64 (Ino), Offset);
         Map_Set (Data.Moved_Entries, Offset, Unsigned_64 (Ino));
      else
         Ino := File_Inode_Number (Offset);
      end if;
   end Add_Inode;

   procedure Move_Inode
      (Data : not null FAT_Data_Acc;
       From : Unsigned_64;
       To   : Unsigned_64)
   is
      Ino : File_Inode_Number;
   begin
      Ino := Get_Inode (Data, From);
      Drop_Inode (Data, From);
      Drop_Inode (Data, To);
      if Unsigned_64 (Ino) /= To then
         Map_Set (Data.Moved_Inodes, Unsigned_64 (Ino), To);
         Map_Set (Data.Moved_Entries, To, Unsigned_64 (Ino));
      end if;
   end Move_Inode;

   procedure Drop_Inode
      (Data   : not null FAT_Data_Acc;
       Offset : Unsigned_64)
   is
      Ino   : Unsigned_64;
      Found : Boolean;
   begin
      Map_Get (Data.Moved_Entries, Offset, Ino, Found);
      if Found then
         Map_Remove (Data.Moved_Entries, Offset);
         Map_Remove (Data.Moved_Inodes, Ino);
      end if;
   end Drop_Inode;

   procedure Read_Entry
      (Data    : not null FAT_Data_Acc;
       Offset  : Unsigned_64;
       Result  : out Directory_Entry;
       Success : out Boolean)
   is
      Ret_Count   : Natural;
      Succ        : Devices.Dev_Status;
      Result_Data : Operation_Data (1 .. Directory_Entry'Size / 8)
         with Import, Address => Result'Address;
   begin
      Devices.Read
         (Handle    => Data.Handle,
          Offset    => Offset,
          Data      => Result_Data,
          Ret_Count => Ret_Count,
          Success   => Succ);
      Success := Succ = Devices.Dev_Success and
                 Ret_Count = Result_Data'Length;
   end Read_Entry;

   procedure Write_Entry
      (Data    : not null FAT_Data_Acc;
       Offset  : Unsigned_64;
       Ent     : Directory_Entry;
       Success : out Boolean)
   is
      Ret_Count : Natural;
      Succ      : Devices.Dev_Status;
      Ent_Data  : Operation_Data (1 .. Directory_Entry'Size / 8)
         with Import, Address => Ent'Address;
   begin
      Devices.Write
         (Handle    => Data.Handle,
          Offset    => Offset,
          Data      => Ent_Data,
          Ret_Count => Ret_Count,
          Success   => Succ);
      Success := Succ = Devices.Dev_Success and
                 Ret_Count = Ent_Data'Length;
   end Write_Entry;

   procedure Start_Walk
      (Data      : not null FAT_Data_Acc;
       Directory : Unsigned_32;
       Walk      : out Directory_Walk)
   is
   begin
      if Directory /= 0 then
         Walk := (Directory, 0, Directory, Cluster_Offset (Data, Directory));
      elsif Data.Kind = FAT32 then
         Walk := (0, 0, Data.Root_Cluster,
                  Cluster_Offset (Data, Data.Root_Cluster));
      else
         Walk := (0, 0, 0, Data.Root_Offset);
      end if;
   end Start_Walk;

   procedure Advance_Walk
      (Data    : not null FAT_Data_Acc;
       Walk    : in out Directory_Walk;
       Success : out Boolean)
   is
      Per_Cluster : Unsigned_32;
      Next        : Unsigned_32;
   begin
      Per_Cluster := Data.Cluster_Size / Entry_Size;
      Success     := True;
      if Walk.Offset = 0 then
         return;
      end if;

      Walk.Index := Walk.Index + 1;
      if Walk.Cluster = 0 then
         if Walk.Index < Data.Root_Entries then
            Walk.Offset := Walk.Offset + Entry_Size;
         else
            Walk.Offset := 0;
         end if;
      elsif Walk.Index >= Max_Directory_Entries then
         Walk.Offset := 0;
      elsif Walk.Index mod Per_Cluster /= 0 then
         Walk.Offset := Walk.Offset + Entry_Size;
      else
         Next_Cluster (Data, Walk.Cluster, Next, Success);
         if not Success or Next = 0 then
            Walk.Offset := 0;
         else
            Walk.Cluster := Next;
            Walk.Offset  := Cluster_Offset (Data, Next);
         end if;
      end if;
   exception
      when Constraint_Error =>
         Messages.Put_Line ("exception while walking a FAT directory");
         Walk.Offset := 0;
         Success     := False;
   end Advance_Walk;

   procedure Next_Entry
      (Data    : not null FAT_Data_Acc;
       Walk    : in out Directory_Walk;
       Info    : out Entry_Info;
       Found   : out Boolean;
       Success : out Boolean)
   is
      Ent : Directory_Entry;

      --  What there is so far of a long name.
      Units   : Name_Units (1 .. Long_Name_Units * Max_Long_Parts);
      Long    : Long_Name_Entry;
      Parts   : Natural    := 0;
      Pending : Natural    := 0;
      Sum     : Unsigned_8 := 0;
      Run     : Slot_Offsets;
      Order   : Natural;
      Is_Long : Boolean;
   begin
      Info    := Empty_Info;
      Units   := [others => 0];
      Run     := [others => 0];
      Found   := False;
      Success := True;

      while Walk.Offset /= 0 loop
         Read_Entry (Data, Walk.Offset, Ent, Success);
         if not Success or Ent.Name (1) = End_Marker then
            return;
         end if;

         --  The parts of a long name have to come in order and agree with
         --  each other, else they are left alone as if not there.
         if Ent.Name (1) = Free_Marker then
            Parts := 0;
         elsif Is_Long_Name (Ent) then
            Long  := To_Long_Name (Ent);
            Order := Natural (Long.Order and not Long_Name_Last);
            if (Long.Order and Long_Name_Last) /= 0 then
               Parts   := (if Order <= Max_Long_Parts then Order else 0);
               Pending := Parts;
               Sum     := Long.Checksum;
            end if;
            if Parts /= 0 and then Pending /= 0 and then
               Order = Pending and then Long.Checksum = Sum
            then
               for I in Unit_Index loop
                  Units ((Order - 1) * Long_Name_Units + I) :=
                     Get_Unit (Long, I);
               end loop;
               Run (Parts - Pending + 1) := Walk.Offset;
               Pending := Pending - 1;
            else
               Parts := 0;
            end if;
         elsif (Ent.Attributes and Directory_Volume_ID) = 0 then
            Info.Ent    := Ent;
            Info.Offset := Walk.Offset;
            Is_Long     := False;
            if Parts /= 0 and Pending = 0 and Name_Checksum (Ent.Name) = Sum
            then
               Info.Slots (1 .. Parts) := Run (1 .. Parts);
               Info.Slot_Len := Parts;
               From_UTF16
                  (Units   => Units (1 .. Parts * Long_Name_Units),
                   Result  => Info.Name,
                   Length  => Info.Name_Len,
                   Success => Is_Long);
            end if;
            if not Is_Long then
               Compose_Short_Name (Ent, Info.Name, Info.Name_Len);
            end if;
            Info.Slot_Len := Info.Slot_Len + 1;
            Info.Slots (Info.Slot_Len) := Walk.Offset;
            Found := True;
         else
            Parts := 0;
         end if;

         Advance_Walk (Data, Walk, Success);
         exit when not Success or Found;
      end loop;
   exception
      when Constraint_Error =>
         Messages.Put_Line ("exception while reading a FAT entry");
         Found   := False;
         Success := False;
   end Next_Entry;

   procedure Find_Entry
      (Data      : not null FAT_Data_Acc;
       Directory : Unsigned_32;
       Name      : String;
       Info      : out Entry_Info;
       Found     : out Boolean;
       Success   : out Boolean)
   is
      Walk      : Directory_Walk;
      Current   : Entry_Info;
      Shown     : String (1 .. 36);
      Shown_Len : Natural;
      Is_Entry  : Boolean;
   begin
      Info  := Empty_Info;
      Found := False;
      Start_Walk (Data, Directory, Walk);
      loop
         Next_Entry (Data, Walk, Current, Is_Entry, Success);
         exit when not Success or not Is_Entry;

         if Current.Name (1 .. Current.Name_Len) = Name then
            Info  := Current;
            Found := True;
            return;
         elsif not Found then
            Compose_Short_Name (Current.Ent, Shown, Shown_Len);
            if Same_Name (Name, Current.Name (1 .. Current.Name_Len)) or else
               Same_Name (Name, Shown (1 .. Shown_Len))
            then
               Info  := Current;
               Found := True;
            end if;
         end if;
      end loop;
   exception
      when Constraint_Error =>
         Messages.Put_Line ("exception while looking up a FAT entry");
         Found   := False;
         Success := False;
   end Find_Entry;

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
   is
      Max_Tail : constant := 9_999;
      type Tail_Set is array (1 .. Max_Tail) of Boolean with Pack;

      Taken      : Tail_Set := [others => False];
      Basis      : String (1 .. 11);
      Shown      : String (1 .. 36);
      Shown_Len  : Natural;
      Base_Len   : Natural;
      Last, Mark : Natural;
      Digit_Len  : Natural;
      Number     : Natural;
      Fits       : Boolean;
      Lossy      : Boolean := False;
      In_Use     : Boolean := False;
      Found      : Boolean;
      Success    : Boolean;
      Walk       : Directory_Walk;
      Info       : Entry_Info;
   begin
      Short   := [others => ' '];
      Clash   := Empty_Info;
      Clashes := False;
      Status  := FS_Success;

      Get_Short_Name (Name, Basis, Fits);
      Has_Long := not Fits;
      if Fits then
         Base_Len := 8;
         while Base_Len > 1 and Basis (Base_Len) = ' ' loop
            Base_Len := Base_Len - 1;
         end loop;
      else
         Make_Basis (Name, Basis, Base_Len, Lossy);
      end if;

      Start_Walk (Data, Directory, Walk);
      loop
         Next_Entry (Data, Walk, Info, Found, Success);
         if not Success then
            Status := FS_IO_Failure;
            return;
         end if;
         exit when not Found;

         if Info.Offset /= Skip and not Clashes then
            Compose_Short_Name (Info.Ent, Shown, Shown_Len);
            if Same_Name (Name, Info.Name (1 .. Info.Name_Len)) or else
               Same_Name (Name, Shown (1 .. Shown_Len))
            then
               Clashes := True;
               Clash   := Info;
            end if;
         end if;

         --  Note which numeric tails the basis has had added already.
         In_Use := In_Use or Info.Ent.Name = Basis;
         if Info.Ent.Name (9 .. 11) = Basis (9 .. 11) then
            Last := 8;
            while Last > 1 and Info.Ent.Name (Last) = ' ' loop
               Last := Last - 1;
            end loop;
            Mark := Last;
            while Mark > 1 and Info.Ent.Name (Mark) in '0' .. '9' loop
               Mark := Mark - 1;
            end loop;
            Digit_Len := Last - Mark;
            if Info.Ent.Name (Mark) = '~' and then Digit_Len in 1 .. 4 and then
               Mark - 1 = Natural'Min (Base_Len, 7 - Digit_Len) and then
               Info.Ent.Name (1 .. Mark - 1) = Basis (1 .. Mark - 1)
            then
               Number := 0;
               for C of Info.Ent.Name (Mark + 1 .. Last) loop
                  Number := Number * 10 + Character'Pos (C) - 48;
               end loop;
               if Number in Tail_Set'Range then
                  Taken (Number) := True;
               end if;
            end if;
         end if;
      end loop;

      if Fits and not In_Use then
         Short := Basis;
         return;
      end if;

      --  A long name the basis shows as only needs a tail if it is taken.
      Has_Long := True;
      Compose_Short_Name
         ((Empty_Entry with delta Name => Basis), Shown, Shown_Len);
      if not Lossy and not In_Use and Same_Name (Name, Shown (1 .. Shown_Len))
      then
         Short := Basis;
         return;
      end if;

      for N in Tail_Set'Range loop
         if not Taken (N) then
            Digit_Len := (if    N < 10   then 1
                          elsif N < 100  then 2
                          elsif N < 1000 then 3
                          else                4);
            Mark := Natural'Min (Base_Len, 7 - Digit_Len);
            Short (Short'First .. Short'First + Mark - 1) := Basis (1 .. Mark);
            Short (Short'First + Mark) := '~';
            Number := N;
            for I in reverse 1 .. Digit_Len loop
               Short (Short'First + Mark + I) :=
                  Character'Val (Character'Pos ('0') + Number mod 10);
               Number := Number / 10;
            end loop;
            Short (Short'First + 8 .. Short'First + 10) := Basis (9 .. 11);
            return;
         end if;
      end loop;
      Status := FS_Full;
   exception
      when Constraint_Error =>
         Messages.Put_Line ("exception while checking a FAT name");
         Has_Long := False;
         Clashes  := False;
         Status   := FS_IO_Failure;
   end Check_Name;

   procedure Find_Free_Run
      (Data      : not null FAT_Data_Acc;
       Directory : Unsigned_32;
       Count     : Positive;
       Slots     : out Slot_Offsets;
       Status    : out FS_Status)
   is
      Walk        : Directory_Walk;
      Ent         : Directory_Entry := Empty_Entry;
      Run         : Natural := 0;
      At_End      : Boolean := False;
      Last, Fresh : Unsigned_32;
      Per_Cluster : Unsigned_32;
      Success     : Boolean;
   begin
      Slots := [others => 0];
      Start_Walk (Data, Directory, Walk);
      while Walk.Offset /= 0 loop
         --  Past the end marker everything is free, whatever it holds.
         if not At_End then
            Read_Entry (Data, Walk.Offset, Ent, Success);
            if not Success then
               Status := FS_IO_Failure;
               return;
            end if;
            At_End := Ent.Name (1) = End_Marker;
         end if;

         if At_End or Ent.Name (1) = Free_Marker then
            Run := Run + 1;
            Slots (Run) := Walk.Offset;
         else
            Run := 0;
         end if;

         Advance_Walk (Data, Walk, Success);
         if not Success then
            Status := FS_IO_Failure;
            return;
         end if;

         --  A run that takes the end marker moves it past itself.
         if Run = Count then
            if At_End and Walk.Offset /= 0 then
               Read_Entry (Data, Walk.Offset, Ent, Success);
               if Success and Ent.Name (1) /= End_Marker then
                  Ent.Name (1) := End_Marker;
                  Write_Entry (Data, Walk.Offset, Ent, Success);
               end if;
            end if;
            Status := (if Success then FS_Success else FS_IO_Failure);
            return;
         end if;
      end loop;

      --  Only a chain can grow, and only as far as a directory can.
      Per_Cluster := Data.Cluster_Size / Entry_Size;
      Last        := Walk.Cluster;
      while Run < Count loop
         if Last = 0 or Walk.Index > Max_Directory_Entries - Per_Cluster then
            Status := FS_Full;
            return;
         end if;

         Allocate_Cluster (Data, Fresh, Status);
         if Status /= FS_Success then
            return;
         end if;
         Zero_Cluster (Data, Fresh, Success);
         if Success then
            Set_FAT_Entry (Data, Last, Fresh, Success);
         end if;
         if not Success then
            Free_Chain (Data, Fresh, Success);
            Status := FS_IO_Failure;
            return;
         end if;

         for I in 0 .. Per_Cluster - 1 loop
            exit when Run = Count;
            Run := Run + 1;
            Slots (Run) := Cluster_Offset (Data, Fresh) +
                           Unsigned_64 (I) * Entry_Size;
         end loop;
         Walk.Index := Walk.Index + Per_Cluster;
         Last       := Fresh;
      end loop;
      Status := FS_Success;
   exception
      when Constraint_Error =>
         Messages.Put_Line ("exception while finding room in a FAT directory");
         Status := FS_IO_Failure;
   end Find_Free_Run;

   procedure Put_Entries
      (Data    : not null FAT_Data_Acc;
       Slots   : Slot_Offsets;
       Parts   : Natural;
       Ent     : Directory_Entry;
       Units   : Name_Units;
       Success : out Boolean)
   is
      Sum      : Unsigned_8;
      Long_Ent : Directory_Entry;
      Long     : Long_Name_Entry with Import, Address => Long_Ent'Address;
      Part     : Natural;
      Position : Natural;
      Value    : Unsigned_16;
   begin
      --  The long name goes first, so that what is left if this stops
      --  halfway is ignored.
      Success := True;
      Sum     := Name_Checksum (Ent.Name);
      for I in 1 .. Parts loop
         Part := Parts - I + 1;
         Long :=
            (Order         => Unsigned_8 (Part) or
                              (if I = 1 then Long_Name_Last else 0),
             Name_1        => [others => 0],
             Attributes    => Directory_LFN,
             Entry_Type    => 0,
             Checksum      => Sum,
             Name_2        => [others => 0],
             First_Cluster => 0,
             Name_3        => [others => 0]);
         for U in Unit_Index loop
            Position := (Part - 1) * Long_Name_Units + U;
            if Position <= Units'Length then
               Value := Units (Units'First + Position - 1);
            elsif Position = Units'Length + 1 then
               Value := 0;
            else
               Value := 16#FFFF#;
            end if;
            Set_Unit (Long, U, Value);
         end loop;
         Write_Entry (Data, Slots (I), Long_Ent, Success);
         if not Success then
            return;
         end if;
      end loop;
      Write_Entry (Data, Slots (Parts + 1), Ent, Success);
   exception
      when Constraint_Error =>
         Messages.Put_Line ("exception while writing FAT entries");
         Success := False;
   end Put_Entries;

   procedure Delete_Entries
      (Data    : not null FAT_Data_Acc;
       Info    : Entry_Info;
       Success : out Boolean)
   is
      Marker    : constant Operation_Data (1 .. 1) :=
         [1 => Character'Pos (Free_Marker)];
      Ret_Count : Natural;
      Succ      : Devices.Dev_Status;
   begin
      --  The short entry goes first, as long name entries alone are ignored.
      Success := True;
      for I in reverse 1 .. Info.Slot_Len loop
         Devices.Write
            (Handle    => Data.Handle,
             Offset    => Info.Slots (I),
             Data      => Marker,
             Ret_Count => Ret_Count,
             Success   => Succ);
         if Succ /= Devices.Dev_Success or Ret_Count /= 1 then
            Success := False;
            return;
         end if;
      end loop;
   exception
      when Constraint_Error =>
         Messages.Put_Line ("exception while deleting FAT entries");
         Success := False;
   end Delete_Entries;

   procedure Make_Directory
      (Data    : not null FAT_Data_Acc;
       Ent     : in out Directory_Entry;
       Parent  : Unsigned_32;
       Cluster : out Unsigned_32;
       Status  : out FS_Status)
   is
      Dots    : Directory_Entry;
      Success : Boolean;
   begin
      Allocate_Cluster (Data, Cluster, Status);
      if Status /= FS_Success then
         return;
      end if;

      Zero_Cluster (Data, Cluster, Success);
      if Success then
         Ent       := Set_First_Cluster (Data, Ent, Cluster);
         Dots      := Ent;
         Dots.Name := ".          ";
         Write_Entry (Data, Cluster_Offset (Data, Cluster), Dots, Success);
      end if;
      if Success then
         Dots      := Set_First_Cluster (Data, Ent, Parent);
         Dots.Name := "..         ";
         Write_Entry
            (Data, Cluster_Offset (Data, Cluster) + Entry_Size, Dots,
             Success);
      end if;

      if not Success then
         Free_Chain (Data, Cluster, Success);
         Cluster := 0;
         Status  := FS_IO_Failure;
      end if;
   end Make_Directory;

   procedure Is_Empty
      (Data      : not null FAT_Data_Acc;
       Directory : Unsigned_32;
       Empty     : out Boolean;
       Success   : out Boolean)
   is
      Walk  : Directory_Walk;
      Info  : Entry_Info;
      Found : Boolean;
   begin
      Empty   := False;
      Success := Is_Valid_Cluster (Data, Directory);
      if not Success then
         return;
      end if;

      Empty := True;
      Start_Walk (Data, Directory, Walk);
      loop
         Next_Entry (Data, Walk, Info, Found, Success);
         exit when not Success or not Found;
         if not Is_Dot_Entry (Info.Ent) then
            Empty := False;
            exit;
         end if;
      end loop;
   end Is_Empty;

   procedure Is_Under
      (Data     : not null FAT_Data_Acc;
       Dir      : Unsigned_32;
       Ancestor : Unsigned_32;
       Result   : out Boolean;
       Success  : out Boolean)
   is
      Current : Unsigned_32 := Dir;
      Ent     : Directory_Entry;
   begin
      Result  := False;
      Success := True;

      --  A loop going up is no tree, and gets cut short.
      for Unused in 1 .. Data.Cluster_Count loop
         if Current = Ancestor then
            Result := True;
            return;
         end if;
         exit when Current = 0;

         Success := Is_Valid_Cluster (Data, Current);
         if Success then
            Read_Entry
               (Data, Cluster_Offset (Data, Current) + Entry_Size, Ent,
                Success);
         end if;
         if not Success or else Ent.Name /= "..         " then
            Success := False;
            return;
         end if;

         Current := First_Cluster (Data, Ent);
         if Current = Data.Root_Cluster then
            Current := 0;
         end if;
      end loop;
      Success := Current = 0;
   end Is_Under;

   procedure Touch_Directory
      (Data : not null FAT_Data_Acc;
       Ino  : File_Inode_Number)
   is
      Offset  : Unsigned_64;
      Ent     : Directory_Entry;
      Tenths  : Unsigned_8;
      Success : Boolean;
   begin
      Offset := (if Ino = Root_Inode then 0 else Get_Offset (Data, Ino));
      if Offset /= 0 then
         Read_Entry (Data, Offset, Ent, Success);
         if Success and not Is_Dot_Entry (Ent) then
            Get_Now (Ent.Modification_Date, Ent.Modification_Time, Tenths);
            Write_Entry (Data, Offset, Ent, Success);
         end if;
      end if;
   end Touch_Directory;

   procedure Forget_Listing (Data : not null FAT_Data_Acc) is
   begin
      Synchronization.Seize (Data.Memo_Lock);
      Data.Listed_Ino := 0;
      Synchronization.Release (Data.Memo_Lock);
   end Forget_Listing;

   procedure Get_FAT_Entry
      (Data    : not null FAT_Data_Acc;
       Cluster : Unsigned_32;
       Value   : out Unsigned_32;
       Success : out Boolean)
   is
      Bytes     : Operation_Data (1 .. 4) := [others => 0];
      Position  : Unsigned_64;
      Width     : Natural;
      Ret_Count : Natural;
      Succ      : Devices.Dev_Status;
   begin
      Value := 0;
      if Cluster > Data.Cluster_Count + 1 then
         Success := False;
         return;
      end if;

      case Data.Kind is
         when FAT12 =>
            Position := Unsigned_64 (Cluster) + Unsigned_64 (Cluster / 2);
            Width    := 2;
         when FAT16 =>
            Position := Unsigned_64 (Cluster) * 2;
            Width    := 2;
         when FAT32 =>
            Position := Unsigned_64 (Cluster) * 4;
            Width    := 4;
      end case;

      Devices.Read
         (Handle    => Data.Handle,
          Offset    => Data.FAT_Offset + Position +
                       Unsigned_64 (Data.Active_FAT) * Data.FAT_Size,
          Data      => Bytes (1 .. Width),
          Ret_Count => Ret_Count,
          Success   => Succ);
      Success := Succ = Devices.Dev_Success and Ret_Count = Width;

      Value := Unsigned_32 (Bytes (1))                    or
               Shift_Left (Unsigned_32 (Bytes (2)), 8)     or
               Shift_Left (Unsigned_32 (Bytes (3)), 16)    or
               Shift_Left (Unsigned_32 (Bytes (4)), 24);
      case Data.Kind is
         when FAT12 =>
            if (Cluster and 1) /= 0 then
               Value := Shift_Right (Value, 4);
            else
               Value := Value and 16#FFF#;
            end if;
            if Value >= 16#FF7# then
               Value := Value or 16#0FFF_F000#;
            end if;
         when FAT16 =>
            if Value >= 16#FFF7# then
               Value := Value or 16#0FFF_0000#;
            end if;
         when FAT32 =>
            Value := Value and 16#0FFF_FFFF#;
      end case;
   exception
      when Constraint_Error =>
         Messages.Put_Line ("exception while reading a FAT entry");
         Value   := 0;
         Success := False;
   end Get_FAT_Entry;

   procedure Next_Cluster
      (Data    : not null FAT_Data_Acc;
       Cluster : Unsigned_32;
       Next    : out Unsigned_32;
       Success : out Boolean)
   is
      Value : Unsigned_32;
   begin
      Next := 0;
      Get_FAT_Entry (Data, Cluster, Value, Success);
      if Success and Value < End_Of_Chain then
         if Is_Valid_Cluster (Data, Value) then
            Next := Value;
         else
            Success := False;
         end if;
      end if;
   end Next_Cluster;

   procedure Walk_Chain
      (Data    : not null FAT_Data_Acc;
       First   : Unsigned_32;
       Index   : Unsigned_32;
       Cluster : out Unsigned_32;
       Reached : out Unsigned_32;
       Success : out Boolean)
   is
      Next : Unsigned_32;
   begin
      Cluster := First;
      Reached := 0;
      Success := Is_Valid_Cluster (Data, First);
      if not Success then
         Cluster := 0;
         return;
      end if;

      Synchronization.Seize (Data.Memo_Lock);
      for P of Data.Chains loop
         if P.First = First and P.Index <= Index and P.Index > Reached then
            Cluster := P.Cluster;
            Reached := P.Index;
         end if;
      end loop;
      Synchronization.Release (Data.Memo_Lock);

      while Reached < Index loop
         Next_Cluster (Data, Cluster, Next, Success);
         exit when not Success or Next = 0;
         Cluster := Next;
         Reached := Reached + 1;
      end loop;

      if Success then
         Remember_Chain (Data, First, Reached, Cluster);
      end if;
   end Walk_Chain;

   procedure Remember_Chain
      (Data    : not null FAT_Data_Acc;
       First   : Unsigned_32;
       Index   : Unsigned_32;
       Cluster : Unsigned_32)
   is
      Slot : Natural := 0;
   begin
      --  A chain keeps a single position, moved along as it is walked.
      if Index /= 0 then
         Synchronization.Seize (Data.Memo_Lock);
         for I in Data.Chains'Range loop
            if Data.Chains (I).First = First then
               Slot := I;
            end if;
         end loop;
         if Slot = 0 then
            Slot := Data.Next_Chain;
            Data.Next_Chain := (if Slot = Chain_Positions'Last
                                then Chain_Positions'First
                                else Slot + 1);
         end if;
         Data.Chains (Slot) := (First, Index, Cluster);
         Synchronization.Release (Data.Memo_Lock);
      end if;
   exception
      when Constraint_Error =>
         Synchronization.Release (Data.Memo_Lock);
   end Remember_Chain;

   procedure Forget_Chain
      (Data  : not null FAT_Data_Acc;
       First : Unsigned_32)
   is
   begin
      Synchronization.Seize (Data.Memo_Lock);
      for P of Data.Chains loop
         if P.First = First then
            P := (0, 0, 0);
         end if;
      end loop;
      Synchronization.Release (Data.Memo_Lock);
   end Forget_Chain;

   procedure Set_FAT_Entry
      (Data    : not null FAT_Data_Acc;
       Cluster : Unsigned_32;
       Value   : Unsigned_32;
       Success : out Boolean)
   is
      Bytes     : Operation_Data (1 .. 4) := [others => 0];
      Position  : Unsigned_64;
      Width     : Natural;
      Raw       : Unsigned_32;
      First     : Unsigned_32;
      Last      : Unsigned_32;
      At_FAT    : Unsigned_64;
      Ret_Count : Natural;
      Succ      : Devices.Dev_Status;
   begin
      Success := Is_Valid_Cluster (Data, Cluster);
      if not Success then
         return;
      end if;

      case Data.Kind is
         when FAT12 =>
            Position := Unsigned_64 (Cluster) + Unsigned_64 (Cluster / 2);
            Width    := 2;
         when FAT16 =>
            Position := Unsigned_64 (Cluster) * 2;
            Width    := 2;
         when FAT32 =>
            Position := Unsigned_64 (Cluster) * 4;
            Width    := 4;
      end case;

      if Data.Is_Mirrored then
         First := 0;
         Last  := Data.FAT_Count - 1;
      else
         First := Data.Active_FAT;
         Last  := Data.Active_FAT;
      end if;

      for FAT in First .. Last loop
         --  FAT12 entries share bytes with their neighbours, and FAT32 ones
         --  keep their top 4 bits, so what is there is read first.
         At_FAT := Data.FAT_Offset + Unsigned_64 (FAT) * Data.FAT_Size +
                   Position;
         if Data.Kind /= FAT16 then
            Devices.Read
               (Handle    => Data.Handle,
                Offset    => At_FAT,
                Data      => Bytes (1 .. Width),
                Ret_Count => Ret_Count,
                Success   => Succ);
            if Succ /= Devices.Dev_Success or Ret_Count /= Width then
               Success := False;
               return;
            end if;
         end if;

         Raw := Unsigned_32 (Bytes (1))                    or
                Shift_Left (Unsigned_32 (Bytes (2)), 8)     or
                Shift_Left (Unsigned_32 (Bytes (3)), 16)    or
                Shift_Left (Unsigned_32 (Bytes (4)), 24);
         case Data.Kind is
            when FAT12 =>
               if (Cluster and 1) /= 0 then
                  Raw := (Raw and 16#000F#) or
                         Shift_Left (Value and 16#FFF#, 4);
               else
                  Raw := (Raw and 16#F000#) or (Value and 16#FFF#);
               end if;
            when FAT16 =>
               Raw := Value and 16#FFFF#;
            when FAT32 =>
               Raw := (Raw and 16#F000_0000#) or (Value and 16#0FFF_FFFF#);
         end case;
         for I in 1 .. 4 loop
            Bytes (I) :=
               Unsigned_8 (Shift_Right (Raw, 8 * (I - 1)) and 16#FF#);
         end loop;

         Devices.Write
            (Handle    => Data.Handle,
             Offset    => At_FAT,
             Data      => Bytes (1 .. Width),
             Ret_Count => Ret_Count,
             Success   => Succ);
         if Succ /= Devices.Dev_Success or Ret_Count /= Width then
            Success := False;
            return;
         end if;
      end loop;
   exception
      when Constraint_Error =>
         Messages.Put_Line ("exception while writing a FAT entry");
         Success := False;
   end Set_FAT_Entry;

   procedure Allocate_Cluster
      (Data    : not null FAT_Data_Acc;
       Cluster : out Unsigned_32;
       Status  : out FS_Status)
   is
      Candidate : Unsigned_32;
      Value     : Unsigned_32;
      Success   : Boolean;
   begin
      --  A hint saying there is no room left is checked before believing it.
      Cluster := 0;
      if not Data.Free_Known or else
         (Data.Free_Count = 0 and not Data.Free_Counted)
      then
         Count_Free_Clusters (Data, Success);
         if not Success then
            Status := FS_IO_Failure;
            return;
         end if;
         Data.Free_Counted := True;
      end if;
      if Data.Free_Count = 0 then
         Status := FS_Full;
         return;
      end if;

      --  Going on from the last one taken keeps files in one piece.
      Candidate := Data.Next_Free;
      for Unused in 1 .. Data.Cluster_Count loop
         if not Is_Valid_Cluster (Data, Candidate) then
            Candidate := 2;
         end if;
         Get_FAT_Entry (Data, Candidate, Value, Success);
         if not Success then
            Status := FS_IO_Failure;
            return;
         elsif Value = 0 then
            Set_FAT_Entry (Data, Candidate, Chain_End, Success);
            if not Success then
               Status := FS_IO_Failure;
               return;
            end if;
            Data.Free_Count   := Data.Free_Count - 1;
            Data.Next_Free    := Candidate + 1;
            Data.FSInfo_Dirty := True;
            Cluster := Candidate;
            Status  := FS_Success;
            return;
         end if;
         Candidate := Candidate + 1;
      end loop;

      --  The count was off, as there was nothing to be found.
      Data.Free_Count   := 0;
      Data.Free_Counted := True;
      Status := FS_Full;
   end Allocate_Cluster;

   procedure Free_Chain
      (Data    : not null FAT_Data_Acc;
       First   : Unsigned_32;
       Success : out Boolean)
   is
      Current : Unsigned_32 := First;
      Next    : Unsigned_32;
   begin
      Success := True;
      if First = 0 then
         return;
      end if;

      Forget_Chain (Data, First);
      for Unused in 1 .. Data.Cluster_Count loop
         Next_Cluster (Data, Current, Next, Success);
         exit when not Success;
         Set_FAT_Entry (Data, Current, 0, Success);
         exit when not Success;
         if Data.Free_Known and Data.Free_Count < Data.Cluster_Count then
            Data.Free_Count := Data.Free_Count + 1;
         end if;
         Data.FSInfo_Dirty := True;
         exit when Next = 0;
         Current := Next;
      end loop;
   end Free_Chain;

   procedure Fit_Chain
      (Data    : not null FAT_Data_Acc;
       First   : Unsigned_32;
       Size    : Unsigned_64;
       Success : out Boolean)
   is
      Keep    : Unsigned_64;
      Last    : Unsigned_32;
      Reached : Unsigned_32;
      Next    : Unsigned_32;
   begin
      Success := True;
      if First = 0 then
         return;
      end if;

      Keep := (Size + Unsigned_64 (Data.Cluster_Size) - 1) /
              Unsigned_64 (Data.Cluster_Size);
      if Keep = 0 then
         Free_Chain (Data, First, Success);
         return;
      end if;

      --  The chain is cut before what is past the cut goes.
      Walk_Chain (Data, First, Unsigned_32 (Keep - 1), Last, Reached, Success);
      if not Success or Reached /= Unsigned_32 (Keep - 1) then
         return;
      end if;
      Next_Cluster (Data, Last, Next, Success);
      if not Success or Next = 0 then
         return;
      end if;
      Set_FAT_Entry (Data, Last, Chain_End, Success);
      if Success then
         Forget_Chain (Data, First);
         Free_Chain (Data, Next, Success);
      end if;
   exception
      when Constraint_Error =>
         Messages.Put_Line ("exception while shrinking a FAT chain");
         Success := False;
   end Fit_Chain;

   procedure Grow_Chain
      (Data    : not null FAT_Data_Acc;
       First   : in out Unsigned_32;
       Index   : Unsigned_32;
       Cluster : out Unsigned_32;
       Status  : out FS_Status)
   is
      Reached : Unsigned_32;
      Fresh   : Unsigned_32;
      Success : Boolean;
   begin
      Cluster := 0;
      if First = 0 then
         Allocate_Cluster (Data, First, Status);
         if Status /= FS_Success then
            return;
         end if;
      end if;

      Walk_Chain (Data, First, Index, Cluster, Reached, Success);
      if not Success then
         Cluster := 0;
         Status  := FS_IO_Failure;
         return;
      end if;

      --  New clusters are taken before being linked in.
      while Reached < Index loop
         Allocate_Cluster (Data, Fresh, Status);
         if Status /= FS_Success then
            Cluster := 0;
            return;
         end if;
         Set_FAT_Entry (Data, Cluster, Fresh, Success);
         if not Success then
            Free_Chain (Data, Fresh, Success);
            Cluster := 0;
            Status  := FS_IO_Failure;
            return;
         end if;
         Cluster := Fresh;
         Reached := Reached + 1;
         Remember_Chain (Data, First, Reached, Cluster);
      end loop;
      Status := FS_Success;
   end Grow_Chain;

   procedure Write_Data
      (Data    : not null FAT_Data_Acc;
       First   : in out Unsigned_32;
       Offset  : Unsigned_64;
       Buffer  : Operation_Data;
       Written : out Natural;
       Status  : out FS_Status)
   is
      Cluster_Sz : Unsigned_64;
      Position   : Unsigned_64;
      In_Cluster : Unsigned_64;
      Cluster    : Unsigned_32;
      Step       : Natural;
      Ret_Count  : Natural;
      Succ       : Devices.Dev_Status;
   begin
      Written    := 0;
      Status     := FS_Success;
      Cluster_Sz := Unsigned_64 (Data.Cluster_Size);

      while Written < Buffer'Length loop
         Position   := Offset + Unsigned_64 (Written);
         In_Cluster := Position mod Cluster_Sz;
         Grow_Chain
            (Data, First, Unsigned_32 (Position / Cluster_Sz), Cluster,
             Status);
         exit when Status /= FS_Success;

         Step := Natural (Unsigned_64'Min
            (Unsigned_64 (Buffer'Length - Written), Cluster_Sz - In_Cluster));
         Devices.Write
            (Handle    => Data.Handle,
             Offset    => Cluster_Offset (Data, Cluster) + In_Cluster,
             Data      => Buffer (Buffer'First + Written ..
                                  Buffer'First + Written + Step - 1),
             Ret_Count => Ret_Count,
             Success   => Succ);
         if Succ /= Devices.Dev_Success or Ret_Count /= Step then
            Status := FS_IO_Failure;
            exit;
         end if;
         Written := Written + Step;
      end loop;

      if Status = FS_Full and Written /= 0 then
         Status := FS_Success;
      end if;
   exception
      when Constraint_Error =>
         Messages.Put_Line ("exception while writing FAT data");
         Status := FS_IO_Failure;
   end Write_Data;

   procedure Zero_Data
      (Data    : not null FAT_Data_Acc;
       First   : in out Unsigned_32;
       Offset  : Unsigned_64;
       Count   : Unsigned_64;
       Written : out Unsigned_64;
       Status  : out FS_Status)
   is
      Zeroes : Operation_Data_Acc := null;
      Piece  : Natural;
      Step   : Natural;
      Done   : Natural;
   begin
      Written := 0;
      Status  := FS_Success;
      if Count = 0 then
         return;
      end if;

      Piece  := Natural (Unsigned_64'Min (Count, 16#1_0000#));
      Zeroes := new Operation_Data'(1 .. Piece => 0);
      while Written < Count loop
         Step := Natural (Unsigned_64'Min (Count - Written,
                                           Unsigned_64 (Piece)));
         Write_Data
            (Data, First, Offset + Written, Zeroes (1 .. Step), Done, Status);
         Written := Written + Unsigned_64 (Done);
         exit when Status /= FS_Success or Done /= Step;
      end loop;
      Free (Zeroes);
   exception
      when Constraint_Error =>
         Messages.Put_Line ("exception while zeroing FAT data");
         Free (Zeroes);
         Status := FS_IO_Failure;
   end Zero_Data;

   procedure Zero_Cluster
      (Data    : not null FAT_Data_Acc;
       Cluster : Unsigned_32;
       Success : out Boolean)
   is
      Zeroes    : Operation_Data_Acc := null;
      Piece     : Natural;
      Done      : Unsigned_64 := 0;
      Ret_Count : Natural;
      Succ      : Devices.Dev_Status;
   begin
      Success := True;
      Piece   := Natural (Unsigned_32'Min (Data.Cluster_Size, 16#1_0000#));
      Zeroes  := new Operation_Data'(1 .. Piece => 0);
      while Done < Unsigned_64 (Data.Cluster_Size) loop
         Devices.Write
            (Handle    => Data.Handle,
             Offset    => Cluster_Offset (Data, Cluster) + Done,
             Data      => Zeroes.all,
             Ret_Count => Ret_Count,
             Success   => Succ);
         if Succ /= Devices.Dev_Success or Ret_Count /= Piece then
            Success := False;
            exit;
         end if;
         Done := Done + Unsigned_64 (Piece);
      end loop;
      Free (Zeroes);
   exception
      when Constraint_Error =>
         Messages.Put_Line ("exception while zeroing a FAT cluster");
         Free (Zeroes);
         Success := False;
   end Zero_Cluster;

   procedure Write_FSInfo (Data : not null FAT_Data_Acc) is
      Hints     : Operation_Data (1 .. 8);
      Free      : Unsigned_32;
      Next      : Unsigned_32;
      Ret_Count : Natural;
      Succ      : Devices.Dev_Status;
   begin
      if Data.FSInfo_Offset = 0 or not Data.FSInfo_Dirty or Data.Is_Read_Only
      then
         return;
      end if;

      Free := (if Data.Free_Known then Data.Free_Count else FSInfo_Unknown);
      Next := (if Is_Valid_Cluster (Data, Data.Next_Free)
               then Data.Next_Free
               else FSInfo_Unknown);
      for I in 0 .. 3 loop
         Hints (I + 1) := Unsigned_8 (Shift_Right (Free, 8 * I) and 16#FF#);
         Hints (I + 5) := Unsigned_8 (Shift_Right (Next, 8 * I) and 16#FF#);
      end loop;

      Devices.Write
         (Handle    => Data.Handle,
          Offset    => Data.FSInfo_Offset + FSInfo_Hints_Offset,
          Data      => Hints,
          Ret_Count => Ret_Count,
          Success   => Succ);
      Data.FSInfo_Dirty := Succ /= Devices.Dev_Success or
                           Ret_Count /= Hints'Length;
   exception
      when Constraint_Error =>
         Messages.Put_Line ("exception while writing the FAT32 FSInfo");
   end Write_FSInfo;

   procedure Count_Free_Clusters
      (Data    : not null FAT_Data_Acc;
       Success : out Boolean)
   is
      --  Entries read at a time. It is even so that FAT12 pairs stay whole.
      Chunk  : constant := 2048;
      Buffer : Operation_Data_Acc := new Operation_Data (1 .. Chunk * 4);
      Limit  : constant Unsigned_32 := Data.Cluster_Count + 2;
      First  : Unsigned_32 := 0;
      Total  : Unsigned_32 := 0;
      Count, Bytes, Ret_Count : Natural;
      Position, At_Byte : Unsigned_64;
      Value  : Unsigned_32;
      Succ   : Devices.Dev_Status;
   begin
      Success := True;
      while First < Limit loop
         Count := Natural (Unsigned_32'Min (Chunk, Limit - First));
         case Data.Kind is
            when FAT12 =>
               Position := Unsigned_64 (First) * 3 / 2;
               Bytes    := (Count * 3 + 1) / 2;
            when FAT16 =>
               Position := Unsigned_64 (First) * 2;
               Bytes    := Count * 2;
            when FAT32 =>
               Position := Unsigned_64 (First) * 4;
               Bytes    := Count * 4;
         end case;

         Devices.Read
            (Handle    => Data.Handle,
             Offset    => Data.FAT_Offset + Position +
                          Unsigned_64 (Data.Active_FAT) * Data.FAT_Size,
             Data      => Buffer (1 .. Bytes),
             Ret_Count => Ret_Count,
             Success   => Succ);
         if Succ /= Devices.Dev_Success or Ret_Count /= Bytes then
            Success := False;
            exit;
         end if;

         for I in 0 .. Count - 1 loop
            case Data.Kind is
               when FAT12 =>
                  At_Byte := Unsigned_64 (I) * 3 / 2;
                  Value := Unsigned_32 (Buffer (Natural (At_Byte) + 1)) or
                     Shift_Left (Unsigned_32 (Buffer (Natural (At_Byte) + 2)),
                                 8);
                  Value := (if I mod 2 = 1 then Shift_Right (Value, 4)
                            else Value and 16#FFF#);
               when FAT16 =>
                  Value := Unsigned_32 (Buffer (I * 2 + 1)) or
                     Shift_Left (Unsigned_32 (Buffer (I * 2 + 2)), 8);
               when FAT32 =>
                  Value := (Unsigned_32 (Buffer (I * 4 + 1))              or
                     Shift_Left (Unsigned_32 (Buffer (I * 4 + 2)), 8)     or
                     Shift_Left (Unsigned_32 (Buffer (I * 4 + 3)), 16)    or
                     Shift_Left (Unsigned_32 (Buffer (I * 4 + 4)), 24)) and
                     16#0FFF_FFFF#;
            end case;
            if Value = 0 and First + Unsigned_32 (I) >= 2 then
               Total := Total + 1;
            end if;
         end loop;
         First := First + Unsigned_32 (Count);
      end loop;

      if Success then
         Data.Free_Count := Total;
         Data.Free_Known := True;
      end if;
      Free (Buffer);
   exception
      when Constraint_Error =>
         Messages.Put_Line ("exception while counting FAT free clusters");
         Free (Buffer);
         Success := False;
   end Count_Free_Clusters;

   procedure Compose_Short_Name
      (Ent    : Directory_Entry;
       Result : out String;
       Length : out Natural)
   is
      Base_Len : Natural := 8;
      Ext_Len  : Natural := 3;
      Success  : Boolean;

      --  Lowercasing goes as far as Latin-1, which is what 437 has letters
      --  of besides a few Greek ones.
      procedure Put (C : Character; Lower : Boolean) is
         Code : Unsigned_32 := Character'Pos (C);
      begin
         if Code >= 16#80# then
            Code := Unsigned_32 (CP437 (Unsigned_8 (Code)));
         elsif Code < 16#20# or C = '/' then
            Code := Character'Pos ('_');
         end if;
         if Lower and (Code in 16#41# .. 16#5A# or
                       (Code in 16#C0# .. 16#DE# and Code /= 16#D7#))
         then
            Code := Code + 32;
         end if;
         Put_UTF8 (Code, Result, Length, Success);
      exception
         when Constraint_Error =>
            Success := False;
      end Put;
   begin
      Result := [others => ' '];
      Length := 0;
      while Base_Len > 0 and then Ent.Name (Base_Len) = ' ' loop
         Base_Len := Base_Len - 1;
      end loop;
      while Ext_Len > 0 and then Ent.Name (8 + Ext_Len) = ' ' loop
         Ext_Len := Ext_Len - 1;
      end loop;

      for I in 1 .. Base_Len loop
         if I = 1 and Ent.Name (I) = Escaped_Marker then
            Put (Free_Marker, False);
         else
            Put (Ent.Name (I), (Ent.Case_Flags and Case_Lower_Base) /= 0);
         end if;
      end loop;
      if Ext_Len /= 0 then
         Put ('.', False);
         for I in 9 .. 8 + Ext_Len loop
            Put (Ent.Name (I), (Ent.Case_Flags and Case_Lower_Ext) /= 0);
         end loop;
      end if;
   exception
      when Constraint_Error =>
         Messages.Put_Line ("exception while composing a FAT name");
         Result := [others => ' '];
         Length := 0;
   end Compose_Short_Name;

   procedure From_UTF16
      (Units   : Name_Units;
       Result  : out String;
       Length  : out Natural;
       Success : out Boolean)
   is
      Index : Natural;
      Code  : Unsigned_32;
   begin
      Result  := [others => ' '];
      Length  := 0;
      Success := True;
      Index   := Units'First;

      while Success and then Index <= Units'Last and then Units (Index) /= 0
      loop
         Code  := Unsigned_32 (Units (Index));
         Index := Index + 1;
         if Code in 16#D800# .. 16#DBFF# and then Index <= Units'Last and then
            Units (Index) in 16#DC00# .. 16#DFFF#
         then
            Code := 16#1_0000# + Shift_Left (Code - 16#D800#, 10) +
                    (Unsigned_32 (Units (Index)) - 16#DC00#);
            Index := Index + 1;
         end if;

         --  A lone surrogate has no UTF-8, and a slash cannot be in a name.
         if Code in 16#D800# .. 16#DFFF# or Code = Character'Pos ('/') then
            Success := False;
         else
            Put_UTF8 (Code, Result, Length, Success);
         end if;
      end loop;

      Success := Success and Length /= 0;
   exception
      when Constraint_Error =>
         Messages.Put_Line ("exception while decoding a FAT long name");
         Result  := [others => ' '];
         Length  := 0;
         Success := False;
   end From_UTF16;

   procedure Put_UTF8
      (Code    : Unsigned_32;
       Result  : in out String;
       Length  : in out Natural;
       Success : out Boolean)
   is
      Count : Natural;
      Lead  : Unsigned_32;
   begin
      if Code < 16#80# then
         Count := 1;
         Lead  := 0;
      elsif Code < 16#800# then
         Count := 2;
         Lead  := 16#C0#;
      elsif Code < 16#1_0000# then
         Count := 3;
         Lead  := 16#E0#;
      else
         Count := 4;
         Lead  := 16#F0#;
      end if;

      Success := Result'Length - Length >= Count;
      if Success then
         for I in 1 .. Count loop
            Result (Result'First + Length + Count - I) :=
               (if I = Count
                then Character'Val (Lead or Shift_Right (Code, 6 * (I - 1)))
                else Character'Val
                   (16#80# or (Shift_Right (Code, 6 * (I - 1)) and 16#3F#)));
         end loop;
         Length := Length + Count;
      end if;
   exception
      when Constraint_Error =>
         Messages.Put_Line ("exception while encoding a FAT name");
         Success := False;
   end Put_UTF8;

   function Get_Unit
      (Long  : Long_Name_Entry;
       Index : Unit_Index) return Unsigned_16
   is
      Low, High : Unsigned_8;
   begin
      case Index is
         when 1 .. 5 =>
            Low  := Long.Name_1 (Index * 2 - 1);
            High := Long.Name_1 (Index * 2);
         when 6 .. 11 =>
            Low  := Long.Name_2 (Index * 2 - 11);
            High := Long.Name_2 (Index * 2 - 10);
         when 12 .. 13 =>
            Low  := Long.Name_3 (Index * 2 - 23);
            High := Long.Name_3 (Index * 2 - 22);
      end case;
      return Unsigned_16 (Low) or Shift_Left (Unsigned_16 (High), 8);
   exception
      when Constraint_Error =>
         return 0;
   end Get_Unit;

   procedure Set_Unit
      (Long  : in out Long_Name_Entry;
       Index : Unit_Index;
       Value : Unsigned_16)
   is
      Low, High : Unsigned_8;
   begin
      Low  := Unsigned_8 (Value and 16#FF#);
      High := Unsigned_8 (Shift_Right (Value, 8));
      case Index is
         when 1 .. 5 =>
            Long.Name_1 (Index * 2 - 1) := Low;
            Long.Name_1 (Index * 2)     := High;
         when 6 .. 11 =>
            Long.Name_2 (Index * 2 - 11) := Low;
            Long.Name_2 (Index * 2 - 10) := High;
         when 12 .. 13 =>
            Long.Name_3 (Index * 2 - 23) := Low;
            Long.Name_3 (Index * 2 - 22) := High;
      end case;
   exception
      when Constraint_Error =>
         null;
   end Set_Unit;

   function Name_Checksum (Name : String) return Unsigned_8 is
      Sum : Unsigned_8 := 0;
   begin
      for C of Name loop
         Sum := Rotate_Right (Sum, 1) + Unsigned_8 (Character'Pos (C));
      end loop;
      return Sum;
   end Name_Checksum;

   procedure To_UTF16
      (Name    : String;
       Units   : out Name_Units;
       Count   : out Natural;
       Success : out Boolean)
   is
      Index  : Natural;
      Length : Natural;
      Code   : Unsigned_32;
      Byte   : Unsigned_32;
   begin
      Units   := [others => 0];
      Count   := 0;
      Success := False;

      --  Trailing dots and spaces are dropped by Windows, and so cannot be
      --  told apart from a name without them.
      if Name'Length = 0 or else Name = "." or else Name = ".." or else
         Name (Name'Last) = '.' or else Name (Name'Last) = ' '
      then
         return;
      end if;

      Index := Name'First;
      while Index <= Name'Last loop
         Code := Character'Pos (Name (Index));
         if Code < 16#80# then
            Length := 1;
         elsif Code in 16#C2# .. 16#DF# then
            Length := 2;
            Code   := Code and 16#1F#;
         elsif Code in 16#E0# .. 16#EF# then
            Length := 3;
            Code   := Code and 16#0F#;
         elsif Code in 16#F0# .. 16#F4# then
            Length := 4;
            Code   := Code and 16#07#;
         else
            return;
         end if;
         if Name'Last - Index < Length - 1 then
            return;
         end if;

         for I in 1 .. Length - 1 loop
            Byte := Character'Pos (Name (Index + I));
            if Byte not in 16#80# .. 16#BF# then
               return;
            end if;
            Code := Shift_Left (Code, 6) or (Byte and 16#3F#);
         end loop;
         if (Length = 3 and Code < 16#800#)                             or
            (Length = 4 and (Code < 16#1_0000# or Code > 16#10_FFFF#))   or
            Code in 16#D800# .. 16#DFFF#                                 or
            Code < 16#20#                                                or
            (Code < 16#80# and then Character'Val (Code) in
               '"' | '*' | '/' | ':' | '<' | '>' | '?' | '\' | '|')
         then
            return;
         end if;

         if Code >= 16#1_0000# then
            if Units'Length - Count < 2 then
               return;
            end if;
            Code := Code - 16#1_0000#;
            Units (Units'First + Count) :=
               Unsigned_16 (16#D800# + Shift_Right (Code, 10));
            Units (Units'First + Count + 1) :=
               Unsigned_16 (16#DC00# + (Code and 16#3FF#));
            Count := Count + 2;
         else
            if Units'Length - Count < 1 then
               return;
            end if;
            Units (Units'First + Count) := Unsigned_16 (Code);
            Count := Count + 1;
         end if;
         Index := Index + Length;
      end loop;

      Success := True;
   exception
      when Constraint_Error =>
         Messages.Put_Line ("exception while encoding a FAT long name");
         Count   := 0;
         Success := False;
   end To_UTF16;

   procedure Get_Short_Name
      (Name  : String;
       Short : out String;
       Fits  : out Boolean)
   is
      Dot      : Natural := 0;
      Base_Len : Natural;
      Ext_Len  : Natural;
   begin
      Short := [others => ' '];
      Fits  := False;
      if Name'Length = 0 or else Name'Length > 12 or else
         Name (Name'First) = '.'
      then
         return;
      end if;

      for I in Name'Range loop
         if Name (I) = '.' then
            if Dot /= 0 then
               return;
            end if;
            Dot := I;
         elsif not Is_Short_Char (Name (I)) then
            return;
         end if;
      end loop;

      Base_Len := (if Dot = 0 then Name'Length else Dot - Name'First);
      Ext_Len  := (if Dot = 0 then 0 else Name'Last - Dot);
      if Base_Len not in 1 .. 8 or Ext_Len > 3 or (Dot /= 0 and Ext_Len = 0)
      then
         return;
      end if;

      Short (Short'First .. Short'First + Base_Len - 1) :=
         Name (Name'First .. Name'First + Base_Len - 1);
      if Ext_Len /= 0 then
         Short (Short'First + 8 .. Short'First + 7 + Ext_Len) :=
            Name (Dot + 1 .. Name'Last);
      end if;
      Fits := True;
   exception
      when Constraint_Error =>
         Messages.Put_Line ("exception while shortening a FAT name");
         Fits := False;
   end Get_Short_Name;

   procedure Make_Basis
      (Name     : String;
       Basis    : out String;
       Base_Len : out Natural;
       Lossy    : out Boolean)
   is
      Start    : Natural;
      Last_Dot : Natural := 0;
      Ext_Len  : Natural := 0;
      C        : Character;
   begin
      Basis    := [others => ' '];
      Base_Len := 0;
      Lossy    := False;

      --  Leading dots go, and the last dot left splits off the extension.
      Start := Name'First;
      while Start <= Name'Last and then Name (Start) = '.' loop
         Start := Start + 1;
      end loop;
      for I in Start .. Name'Last loop
         if Name (I) = '.' then
            Last_Dot := I;
         end if;
      end loop;

      --  Spaces and dots go as well, and any character that has no place in
      --  a short name turns into an underscore, once for a whole UTF-8 one.
      for I in Start .. Name'Last loop
         C := Name (I);
         if C /= ' ' and C /= '.' and
            Character'Pos (C) not in 16#80# .. 16#BF#
         then
            if Character'Pos (C) >= 16#C0# or else
               not Is_Short_Char (Ada.Characters.Handling.To_Upper (C))
            then
               C     := '_';
               Lossy := True;
            else
               C := Ada.Characters.Handling.To_Upper (C);
            end if;

            if Last_Dot /= 0 and I > Last_Dot then
               if Ext_Len < 3 then
                  Ext_Len := Ext_Len + 1;
                  Basis (Basis'First + 7 + Ext_Len) := C;
               end if;
            elsif Base_Len < 8 then
               Base_Len := Base_Len + 1;
               Basis (Basis'First + Base_Len - 1) := C;
            end if;
         end if;
      end loop;

      if Base_Len = 0 then
         Base_Len := 1;
         Basis (Basis'First) := '_';
         Lossy := True;
      end if;
   exception
      when Constraint_Error =>
         Messages.Put_Line ("exception while making a FAT short name");
         Basis    := [others => '_'];
         Base_Len := 8;
         Lossy    := True;
   end Make_Basis;

   function Same_Name (Left, Right : String) return Boolean is
   begin
      if Left'Length /= Right'Length then
         return False;
      end if;
      for I in 0 .. Left'Length - 1 loop
         if Ada.Characters.Handling.To_Upper (Left (Left'First + I)) /=
            Ada.Characters.Handling.To_Upper (Right (Right'First + I))
         then
            return False;
         end if;
      end loop;
      return True;
   exception
      when Constraint_Error =>
         return False;
   end Same_Name;

   procedure Get_Now
      (Date     : out Unsigned_16;
       Day_Time : out Unsigned_16;
       Tenths   : out Unsigned_8)
   is
      Stamp : Time.Timestamp;
   begin
      Arch.Clocks.Get_Real_Time (Stamp);
      From_Epoch (Stamp.Seconds, Date, Day_Time);
      Tenths := Unsigned_8 ((Stamp.Seconds and 1) * 100 +
                            Unsigned_64'Min (Stamp.Nanoseconds / 10_000_000,
                                             99));
   exception
      when Constraint_Error =>
         Tenths := 0;
   end Get_Now;

   procedure From_Epoch
      (Epoch    : Unsigned_64;
       Date     : out Unsigned_16;
       Day_Time : out Unsigned_16)
   is
      Year   : Time.Year;
      Month  : Time.Month;
      Day    : Time.Day;
      Hour   : Time.Hours;
      Minute : Time.Minutes;
      Second : Time.Seconds;
   begin
      --  Dates go from 1980 to 2107, and what is outside sticks to the ends.
      Time.Epoch_To_Time (Epoch, Year, Month, Day, Hour, Minute, Second);
      if Year < 1980 then
         Date     := Shift_Left (1, 5) or 1;
         Day_Time := 0;
      elsif Year > 2107 then
         Date     := Shift_Left (127, 9) or Shift_Left (12, 5) or 31;
         Day_Time := Shift_Left (23, 11) or Shift_Left (59, 5) or 29;
      else
         Date     := Shift_Left (Unsigned_16 (Year - 1980), 9) or
                     Shift_Left (Unsigned_16 (Month), 5)        or
                     Unsigned_16 (Day);
         Day_Time := Shift_Left (Unsigned_16 (Hour), 11)        or
                     Shift_Left (Unsigned_16 (Minute), 5)       or
                     Unsigned_16 (Second / 2);
      end if;
   exception
      when Constraint_Error =>
         Date     := Shift_Left (1, 5) or 1;
         Day_Time := 0;
   end From_Epoch;

   function To_Epoch (Date, Day_Time : Unsigned_16) return Unsigned_64 is
      Year   : constant Natural := Natural (Shift_Right (Date, 9)) + 1980;
      Month  : constant Natural := Natural (Shift_Right (Date, 5) and 16#F#);
      Day    : constant Natural := Natural (Date and 16#1F#);
      Hour   : constant Natural := Natural (Shift_Right (Day_Time, 11));
      Minute : constant Natural :=
         Natural (Shift_Right (Day_Time, 5) and 16#3F#);
      Second : constant Natural := Natural (Day_Time and 16#1F#) * 2;
   begin
      if Month  not in Time.Month   or Day    not in Time.Day     or
         Hour   not in Time.Hours   or Minute not in Time.Minutes or
         Second not in Time.Seconds
      then
         return 0;
      end if;
      return Time.Time_To_Epoch (Year, Month, Day, Hour, Minute, Second);
   exception
      when Constraint_Error =>
         return 0;
   end To_Epoch;
   ----------------------------------------------------------------------------
   procedure Map_Get
      (Map   : Number_Map;
       Key   : Unsigned_64;
       Value : out Unsigned_64;
       Found : out Boolean)
   is
      Index : Natural;
   begin
      Value := 0;
      Found := False;
      if Map.Pairs = null then
         return;
      end if;

      Index := Map_Index (Map, Key);
      for Unused in Map.Pairs'Range loop
         exit when Map.Pairs (Index).Key = Empty_Key;
         if Map.Pairs (Index).Key = Key then
            Value := Map.Pairs (Index).Value;
            Found := True;
            return;
         end if;
         Index := (if Index = Map.Pairs'Last then 0 else Index + 1);
      end loop;
   exception
      when Constraint_Error =>
         Value := 0;
         Found := False;
   end Map_Get;

   procedure Map_Set
      (Map   : in out Number_Map;
       Key   : Unsigned_64;
       Value : Unsigned_64)
   is
      Index : Natural;
      Spare : Natural;
      Reuse : Boolean := False;
   begin
      if Map.Pairs = null or else (Map.Used + 1) * 4 > Map.Pairs'Length * 3
      then
         Map_Grow (Map);
      end if;

      --  A pair that is there gets its value replaced, else the new one goes
      --  in the first slot that is free or that a removed pair had.
      Index := Map_Index (Map, Key);
      Spare := Index;
      for Unused in Map.Pairs'Range loop
         exit when Map.Pairs (Index).Key = Empty_Key;
         if Map.Pairs (Index).Key = Key then
            Map.Pairs (Index).Value := Value;
            return;
         elsif Map.Pairs (Index).Key = Removed_Key and not Reuse then
            Spare := Index;
            Reuse := True;
         end if;
         Index := (if Index = Map.Pairs'Last then 0 else Index + 1);
      end loop;

      if not Reuse then
         Spare    := Index;
         Map.Used := Map.Used + 1;
      end if;
      Map.Pairs (Spare) := (Key, Value);
      Map.Count := Map.Count + 1;
   exception
      when Constraint_Error =>
         Messages.Put_Line ("exception while setting a FAT inode number");
   end Map_Set;

   procedure Map_Remove (Map : in out Number_Map; Key : Unsigned_64) is
      Index : Natural;
   begin
      if Map.Pairs = null then
         return;
      end if;

      Index := Map_Index (Map, Key);
      for Unused in Map.Pairs'Range loop
         exit when Map.Pairs (Index).Key = Empty_Key;
         if Map.Pairs (Index).Key = Key then
            Map.Pairs (Index).Key := Removed_Key;
            Map.Count := Map.Count - 1;
            return;
         end if;
         Index := (if Index = Map.Pairs'Last then 0 else Index + 1);
      end loop;
   exception
      when Constraint_Error =>
         Messages.Put_Line ("exception while removing a FAT inode number");
   end Map_Remove;

   procedure Map_Free (Map : in out Number_Map) is
   begin
      Free (Map.Pairs);
      Map := (null, 0, 0);
   end Map_Free;

   procedure Map_Grow (Map : in out Number_Map) is
      Old   : Number_Pairs_Acc := Map.Pairs;
      Size  : Natural := 64;
      Index : Natural;
   begin
      --  The slots are a power of two, and at most half taken afterwards.
      while Size < (Map.Count + 1) * 2 loop
         Size := Size * 2;
      end loop;
      Map := (new Number_Pairs'(0 .. Size - 1 => (Empty_Key, 0)), 0, 0);

      if Old /= null then
         for Pair of Old.all loop
            if Pair.Key /= Empty_Key and Pair.Key /= Removed_Key then
               Index := Map_Index (Map, Pair.Key);
               while Map.Pairs (Index).Key /= Empty_Key loop
                  Index := (if Index = Map.Pairs'Last then 0 else Index + 1);
               end loop;
               Map.Pairs (Index) := Pair;
               Map.Used  := Map.Used + 1;
               Map.Count := Map.Count + 1;
            end if;
         end loop;
         Free (Old);
      end if;
   exception
      when Constraint_Error =>
         Messages.Put_Line ("exception while growing FAT inode numbers");
   end Map_Grow;

   function Map_Index (Map : Number_Map; Key : Unsigned_64) return Natural is
   begin
      --  Fibonacci hashing, keeping the bits that the product mixes the most.
      return Natural (Shift_Right (Key * 16#9E37_79B9_7F4A_7C15#, 32) and
                      Unsigned_64 (Map.Pairs'Last));
   exception
      when Constraint_Error =>
         return 0;
   end Map_Index;
end VFS.FAT;
