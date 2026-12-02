--  userland-process.adb: Process registry, PIDs, and all the fuzz.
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

with Alignment;
with Messages;
with Ada.Unchecked_Conversion;
with Ada.Unchecked_Deallocation;
with Arch.Local;
with Arch.Clocks;
with Cryptography.Random;
with Userland.Memory_Locations;
with IPC.FileLock;
with Arch.MMU;
with Virtualization;

package body Userland.Process with SPARK_Mode => Off is
   procedure Free is new Ada.Unchecked_Deallocation
      (Process_Data, Process_Data_Acc);
   procedure Free is new Ada.Unchecked_Deallocation
      (File_Arr, File_Arr_Acc);

   --  A description can be held by several processes, so the count of its
   --  holders changes under one lock.
   Description_Mutex : aliased Synchronization.Mutex :=
      Synchronization.Unlocked_Mutex;

   --  Taking down another process waits for its threads to leave the
   --  kernel, and one of those may be taking down ours, each then waiting
   --  for the other, so such teardowns take turns.
   Kill_Mutex : aliased Synchronization.Binary_Semaphore :=
      Synchronization.Unlocked_Semaphore;
   Kill_Busy  : Boolean := False;

   procedure Take_Kill_Turn (Success : out Boolean);
   procedure Give_Kill_Turn;

   --  The 38 signals of Signal_Bitmap as one word.
   type Unsigned_38 is mod 2 ** 38;

   --  A signal's place in the word userland passes, where bit N - 1 stands
   --  for signal N. The representation is the position plus one, so the
   --  position is the bit.
   function Bit_Of (Sig : Signal) return Unsigned_64;

   function Bit_Of (Sig : Signal) return Unsigned_64 is
   begin
      return Shift_Left (Unsigned_64 (1), Signal'Pos (Sig));
   exception
      when Constraint_Error =>
         return 0;
   end Bit_Of;

   Do_ASLR : Boolean := True;

   procedure Init is
   begin
      Registry := new Process_Arr'(others => null);
      Thread_Sigs := new Thread_Signal_Arr;
      Clear_All_Thread_Signals;
      Synchronization.Release (Registry_Mutex);
   end Init;

   procedure Disable_ASLR is
   begin
      Do_ASLR := False;
   end Disable_ASLR;

   procedure List_All (List : out Process_Info_Arr; Total : out Natural) is
      Curr_Index : Natural := 0;
   begin
      List :=
         [others =>
            (Identifier      => [others => ' '],
             Identifier_Len  => 0,
             Process         => Error_PID,
             Parent          => 0,
             User            => 0,
             Is_Being_Traced => False,
             Has_Exited      => False)];
      Total := 0;

      Synchronization.Seize (Registry_Mutex);
      for I in Registry.all'Range loop
         if Registry (I) /= null then
            Total := Total + 1;
            if Curr_Index < List'Length then
               Synchronization.Seize (Registry (I).Data_Mutex);
               List (List'First + Curr_Index) :=
                  (Identifier      => Registry (I).Identifier (1 .. 20),
                   Identifier_Len  => Registry (I).Identifier_Len,
                   Process         => I,
                   Parent          => Registry (I).Parent,
                   User            => Registry (I).User,
                   Is_Being_Traced => Registry (I).Is_Traced,
                   Has_Exited      => Registry (I).Did_Exit);
               Curr_Index := Curr_Index + 1;
               Synchronization.Release (Registry (I).Data_Mutex);
            end if;
         end if;
      end loop;
      Synchronization.Release (Registry_Mutex);
   exception
      when Constraint_Error =>
         Synchronization.Release (Registry_Mutex);
         Total := 0;
   end List_All;

   procedure Create_Process (Parent : PID; Returned : out PID) is
      P : PID renames Parent;

      --  PIDs still in use as process group or session IDs, which are not
      --  given to new processes.
      Held : array (Process_Arr'Range) of Boolean := [others => False];
      Group, Session : Unsigned_32;
   begin
      Returned := Error_PID;

      Synchronization.Seize (Registry_Mutex);
      --  The locks of the processes are not taken, as IDs change with this
      --  lock held, see Set_PGID, or to the PID of a live process, which is
      --  not free anyway, see Create_Session.
      for Proc of Registry.all loop
         if Proc /= null then
            Group   := Proc.Process_Group;
            Session := Proc.Session_ID;
            if Group in 1 .. Unsigned_32 (Process_Arr'Last) then
               Held (PID (Group)) := True;
            end if;
            if Session in 1 .. Unsigned_32 (Process_Arr'Last) then
               Held (PID (Session)) := True;
            end if;
         end if;
      end loop;

      for I in Registry.all'Range loop
         if Registry (I) = null and then not Held (I) then
            Registry (I) := new Process_Data'
               (Data_Mutex      => Synchronization.Unlocked_Mutex,
                Controlling_TTY => null,
                Raised_Signals  => [others => False],
                Pending_Bits    => 0,
                Signal_Origins  => [others => Kernel_Origin],
                Queued_Signals  =>
                   [others => (Signal_Hang_Up, Kernel_Origin)],
                Queued_Count    => 0,
                Signal_Handlers => Default_Signal_Handlers,
                Prio            => Scheduler.Default_Priority,
                Niceness        => Scheduler.Default_Niceness,
                Pol             => Scheduler.Policy_Other,
                Umask           => Default_Umask,
                User            => 0,
                Effective_User  => 0,
                Group           => 0,
                Effective_Group => 0,
                Process_Group   => 0,
                Session_ID      => 0,
                SGroup_Count    => 0,
                SGroups         => [others => 0],
                Identifier      => [others => ' '],
                Identifier_Len  => 0,
                Parent          => 0,
                Is_Traced       => False,
                Tracer_FD       => 0,
                Root_FS         => VFS.Error_Handle,
                Root_Ino        => 0,
                Current_Dir_FS  => VFS.Error_Handle,
                Current_Dir_Ino => 0,
                Thread_List     => [others => Error_TID],
                File_Table => new File_Arr'[others => (False, False, null)],
                SHM_Attachments => [others => (0, IPC.SHM.Error_ID)],
                Common_Map      => null,
                Alloc_Base      => 0,
                Perms           => MAC.Default_Context,
                Signal_Exit     => False,
                Which_Signal    => Signal_Kill,
                Did_Exit        => False,
                Exit_Code       => 0,
                Is_Flushing     => False,
                Is_Exiting      => False,
                VFork_Mark      => False,
                Exec_Mark       => False,
                RR_Sec          => 0,
                RR_NS        => Unsigned_64 (Scheduler.Default_RR_NS_Interval),
                Children_System => (0, 0),
                Children_User   => (0, 0),
                Creation        => (0, 0));

            if Parent /= Error_PID then
               Synchronization.Seize (Registry (P).Data_Mutex);
               Registry (I).Prio            := Registry (P).Prio;
               Registry (I).Niceness        := Registry (P).Niceness;
               Registry (I).Pol             := Registry (P).Pol;
               Registry (I).Controlling_TTY := Registry (P).Controlling_TTY;
               Registry (I).Parent          := Parent;
               Registry (I).Alloc_Base      := Registry (P).Alloc_Base;
               Registry (I).Root_FS         := Registry (P).Root_FS;
               Registry (I).Root_Ino        := Registry (P).Root_Ino;
               Registry (I).Current_Dir_FS  := Registry (P).Current_Dir_FS;
               Registry (I).Current_Dir_Ino := Registry (P).Current_Dir_Ino;
               Registry (I).Perms           := Registry (P).Perms;
               Registry (I).User            := Registry (P).User;
               Registry (I).Effective_User  := Registry (P).Effective_User;
               Registry (I).Group           := Registry (P).Group;
               Registry (I).Effective_Group := Registry (P).Effective_Group;
               Registry (I).Process_Group   := Registry (P).Process_Group;
               Registry (I).Session_ID      := Registry (P).Session_ID;
               Registry (I).SGroup_Count    := Registry (P).SGroup_Count;
               Registry (I).SGroups         := Registry (P).SGroups;
               Registry (I).Umask           := Registry (P).Umask;
               Registry (I).Signal_Handlers := Registry (P).Signal_Handlers;
               Registry (I).RR_Sec          := Registry (P).RR_Sec;
               Registry (I).RR_NS           := Registry (P).RR_NS;
               Synchronization.Release (Registry (P).Data_Mutex);
            else
               VFS.Get_Root
                  (Registry (I).Root_FS,
                   Registry (I).Root_Ino);
               Registry (I).Current_Dir_FS  := Registry (I).Root_FS;
               Registry (I).Current_Dir_Ino := Registry (I).Root_Ino;
               Reassign_Process_Addresses (PID (I));
            end if;

            Arch.Clocks.Get_Monotonic_Time (Registry (I).Creation);

            Returned := PID (I);
            exit;
         end if;
      end loop;
      Synchronization.Release (Registry_Mutex);
   exception
      when Constraint_Error =>
         Synchronization.Release (Registry_Mutex);
         Returned := Error_PID;
   end Create_Process;

   procedure Delete_Process (Process : PID) is
      Var1, Var2, Var3 : Unsigned_64;
   begin
      --  An exited process has let its descriptors and shared memory go
      --  already. One that never ran, such as the child of a fork that failed
      --  half way, has not.
      if Registry (Process).File_Table /= null then
         Flush_Files (Process);
         Free (Registry (Process).File_Table);
      end if;
      Detach_All_SHM (Process);

      Synchronization.Seize (Registry_Mutex);
      Synchronization.Seize (Registry (Process).Data_Mutex);
      Var1 := Registry (Process).Creation.Nanoseconds;
      Var2 := Registry (Process).Children_User.Nanoseconds;
      Var3 := Registry (Process).Children_System.Nanoseconds;
      Free (Registry (Process));
      Synchronization.Release (Registry_Mutex);

      declare
         CVar1 : Cryptography.Random.Crypto_Data (1 .. Var1'Size / 8)
            with Import, Address => Var1'Address;
         CVar2 : Cryptography.Random.Crypto_Data (1 .. Var2'Size / 8)
            with Import, Address => Var2'Address;
         CVar3 : Cryptography.Random.Crypto_Data (1 .. Var3'Size / 8)
            with Import, Address => Var3'Address;
      begin
         Cryptography.Random.Feed_Entropy (CVar1);
         Cryptography.Random.Feed_Entropy (CVar2);
         Cryptography.Random.Feed_Entropy (CVar3);
      end;
   exception
      when Constraint_Error =>
         Synchronization.Release (Registry_Mutex);
   end Delete_Process;

   procedure Get_Controlling_TTY (Proc : PID; TTY : out IPC.PTY.Inner_Acc) is
   begin
      TTY := Registry (Proc).Controlling_TTY;
   exception
      when Constraint_Error =>
         TTY := null;
   end Get_Controlling_TTY;

   procedure Set_Controlling_TTY
      (Proc    : PID;
       TTY     : IPC.PTY.Inner_Acc;
       Success : out Boolean)
   is
   begin
      if Registry (Proc).Controlling_TTY = null then
         Registry (Proc).Controlling_TTY := TTY;
         Success := True;
      else
         Success := False;
      end if;
   exception
      when Constraint_Error =>
         Success := False;
   end Set_Controlling_TTY;

   procedure Clear_Controlling_TTY
      (Proc    : PID;
       TTY     : IPC.PTY.Inner_Acc;
       Success : out Boolean)
   is
   begin
      if Registry (Proc).Controlling_TTY = TTY then
         Registry (Proc).Controlling_TTY := null;
         Success := True;
      else
         Success := False;
      end if;
   exception
      when Constraint_Error =>
         Success := False;
   end Clear_Controlling_TTY;

   procedure Get_Runtime_Times
      (Proc : PID; System, User : out Time.Timestamp)
   is
      Tmp_System, Tmp_User : Time.Timestamp;
   begin
      System := (0, 0);
      User := (0, 0);

      Synchronization.Seize (Registry (Proc).Data_Mutex);

      for Th of Registry (Proc).Thread_List loop
         if Th /= Error_TID then
            Scheduler.Get_Runtimes (Th, Tmp_System, Tmp_User);
            System := System + Tmp_System;
            User := User + Tmp_User;
         end if;
      end loop;

      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         System := (0, 0);
         User := (0, 0);
   end Get_Runtime_Times;

   procedure Get_Children_Runtimes
      (Proc : PID; System, User : out Time.Timestamp)
   is
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      System := Registry (Proc).Children_System;
      User := Registry (Proc).Children_User;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
      System := (0, 0);
      User := (0, 0);
   end Get_Children_Runtimes;

   procedure Get_Elapsed_Time (Proc : PID; Elapsed : out Time.Timestamp) is
   begin
      Arch.Clocks.Get_Monotonic_Time (Elapsed);
      Elapsed := Elapsed - Registry (Proc).Creation;
   exception
      when Constraint_Error =>
         Elapsed := (0, 0);
   end Get_Elapsed_Time;

   procedure Add_Thread
      (Proc    : PID;
       Thread  : Scheduler.TID;
       Success : out Boolean)
   is
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      Success := False;
      if Registry (Proc).Is_Flushing or Registry (Proc).Is_Exiting then
         Synchronization.Release (Registry (Proc).Data_Mutex);
         return;
      end if;
      for I in Registry (Proc).Thread_List'Range loop
         if Registry (Proc).Thread_List (I) = Error_TID then
            Registry (Proc).Thread_List (I) := Thread;
            Scheduler.Set_Niceness (Thread, Registry (Proc).Niceness);
            Scheduler.Set_Priority (Thread, Registry (Proc).Prio);
            Scheduler.Set_Policy (Thread, Registry (Proc).Pol);
            Scheduler.Set_RR_Interval (Thread,
               Registry (Proc).RR_Sec, Registry (Proc).RR_NS);

            --  The thread was made held, and it runs only now that it is
            --  listed.
            Scheduler.Release_Thread (Thread);
            Success := True;
            exit;
         end if;
      end loop;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         Success := False;
   end Add_Thread;

   procedure Get_Thread_Count (Process : PID; Count : out Natural) is
   begin
      Count := 0;
      Synchronization.Seize (Registry (Process).Data_Mutex);
      for I in Registry (Process).Thread_List'Range loop
         if Registry (Process).Thread_List (I) /= Error_TID then
            Count := Count + 1;
         end if;
      end loop;
      Synchronization.Release (Registry (Process).Data_Mutex);
   exception
      when Constraint_Error =>
         Count := 0;
   end Get_Thread_Count;

   procedure Remove_Thread (Proc : PID; Thread : Scheduler.TID) is
      Discard : Natural;
   begin
      Remove_Thread (Proc, Thread, Discard);
   end Remove_Thread;

   procedure Remove_Thread
      (Proc      : PID;
       Thread    : Scheduler.TID;
       Remaining : out Natural)
   is
      Tmp_System, Tmp_User : Time.Timestamp;
   begin
      Remaining := 0;
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      for I in Registry (Proc).Thread_List'Range loop
         if Registry (Proc).Thread_List (I) = Thread then
            Registry (Proc).Thread_List (I) := Error_TID;
            Scheduler.Get_Runtimes (Thread, Tmp_System, Tmp_User);
            if Registry (Proc).Parent /= Error_PID and then
               Registry (Registry (Proc).Parent) /= null
            then
               Registry (Registry (Proc).Parent).Children_System :=
                  Registry (Registry (Proc).Parent).Children_System +
                  Tmp_System;
               Registry (Registry (Proc).Parent).Children_User :=
                  Registry (Registry (Proc).Parent).Children_User +
                  Tmp_User;
            end if;
         elsif Registry (Proc).Thread_List (I) /= Error_TID then
            Remaining := Remaining + 1;
         end if;
      end loop;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         --  Not known to be the last, so not the one to end the process.
         Remaining := 1;
   end Remove_Thread;

   procedure Flush_Threads
      (Proc     : PID;
       For_Exit : Boolean;
       Done     : out Boolean)
   is
      Current_Thread : constant TID := Arch.Local.Get_Current_Thread;
      Parent   : PID;
      Victims  : Thread_Arr;
      Busy     : Boolean;
      Finished : Boolean;
      Tmp_System, Tmp_User : Time.Timestamp;
   begin
      loop
         Synchronization.Seize (Registry (Proc).Data_Mutex);
         Busy     := Registry (Proc).Is_Flushing;
         Finished := Registry (Proc).Is_Exiting;
         exit when not Busy and not Finished;
         Synchronization.Release (Registry (Proc).Data_Mutex);
         if not For_Exit or Finished or Scheduler.Is_Doomed then
            Done := False;
            return;
         end if;
         Scheduler.Yield_If_Able;
      end loop;
      Registry (Proc).Is_Flushing := True;
      Registry (Proc).Is_Exiting  := For_Exit;

      --  The caller keeps its place in the list.
      Victims := Registry (Proc).Thread_List;
      for Thread of Registry (Proc).Thread_List loop
         if Thread /= Error_TID and Thread /= Current_Thread then
            Parent := Registry (Proc).Parent;
            if Parent /= Error_PID and then Registry (Parent) /= null then
               Scheduler.Get_Runtimes (Thread, Tmp_System, Tmp_User);
               Registry (Parent).Children_System :=
                  Registry (Parent).Children_System + Tmp_System;
               Registry (Parent).Children_User :=
                  Registry (Parent).Children_User + Tmp_User;
            end if;
            Thread := Error_TID;
         end if;
      end loop;
      Synchronization.Release (Registry (Proc).Data_Mutex);

      for Thread of Victims loop
         if Thread /= Error_TID and Thread /= Current_Thread then
            Scheduler.Delete_Thread (Thread);
         end if;
      end loop;

      --  A doomed thread still in the kernel finishes what it was doing
      --  before it goes, and until then it may use anything of the process.
      Done := True;
      for Thread of Victims loop
         if Thread /= Error_TID and Thread /= Current_Thread then
            while Scheduler.Is_Alive (Thread, Convert (Proc)) loop
               if not For_Exit and then Scheduler.Is_Doomed then
                  Done := False;
                  exit;
               end if;
               Scheduler.Yield_If_Able;
            end loop;
         end if;
         exit when not Done;
      end loop;

      Synchronization.Seize (Registry (Proc).Data_Mutex);
      Registry (Proc).Is_Flushing := False;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         Done := False;
   end Flush_Threads;

   procedure Reassign_Process_Addresses (Process : PID) is
      package Aln is new Alignment (Unsigned_64);
      Rand_Addr : Unsigned_64;
   begin
      --  Reassign the bump memory allocator address for userland.
      --  We have to do it based on the amount of levels present, since more
      --  levels means more available virtual memory, and thus more entropy
      --  bits.
      if Do_ASLR then
         case Arch.MMU.Paging_Levels is
            when Arch.MMU.Three_Level_Paging =>
               Cryptography.Random.Get_Integer
                  (Userland.Memory_Locations.Min_Memory_Offset,
                   16#80000000#, Rand_Addr);
            when Arch.MMU.Four_Level_Paging =>
               Cryptography.Random.Get_Integer
                  (Userland.Memory_Locations.Min_Memory_Offset,
                   16#F0000000000#, Rand_Addr);
            when Arch.MMU.Five_Level_Paging =>
               Cryptography.Random.Get_Integer
                  (Userland.Memory_Locations.Min_Memory_Offset,
                   16#F0000000000000#, Rand_Addr);
         end case;
         Rand_Addr := Aln.Align_Up (Rand_Addr, Memory.MMU.Page_Size);
      else
         Rand_Addr := Memory_Locations.Min_Memory_Offset;
      end if;

      Synchronization.Seize (Registry (Process).Data_Mutex);
      Registry (Process).Alloc_Base := Rand_Addr;
      Synchronization.Release (Registry (Process).Data_Mutex);

      --  POSIX specifies that signal handlers that are either default or
      --  ignored are copied. Raised signals are also to be cleared
      Registry (Process).Raised_Signals := [others => False];
      Registry (Process).Pending_Bits    := 0;
      Registry (Process).Queued_Count    := 0;
      for Handler of Registry (Process).Signal_Handlers loop
         Handler :=
            (Is_Ignored    => Handler.Is_Ignored,
             Handler_Addr  => System.Null_Address,
             Restorer_Addr => System.Null_Address,
             Mask          => 0,
             Flags         => 0);
      end loop;
   exception
      when Constraint_Error =>
         null;
   end Reassign_Process_Addresses;

   procedure Get_Niceness (Process : PID; Nice : out Scheduler.Niceness) is
   begin
      Synchronization.Seize (Registry (Process).Data_Mutex);
      Nice := Registry (Process).Niceness;
      Synchronization.Release (Registry (Process).Data_Mutex);
   exception
      when Constraint_Error =>
         Nice := 0;
   end Get_Niceness;

   procedure Set_Niceness (Process : PID; Nice : Scheduler.Niceness) is
   begin
      Synchronization.Seize (Registry (Process).Data_Mutex);
      Registry (Process).Niceness := Nice;
      for Thread of Registry (Process).Thread_List loop
         if Thread /= Error_TID then
            Scheduler.Set_Niceness (Thread, Nice);
         end if;
      end loop;
      Synchronization.Release (Registry (Process).Data_Mutex);
   exception
      when Constraint_Error =>
         null;
   end Set_Niceness;

   procedure Pop_VFork_Marker (Process : PID; Marked : out Boolean) is
   begin
      Synchronization.Seize (Registry (Process).Data_Mutex);
      Marked := Registry (Process).VFork_Mark;
      Registry (Process).VFork_Mark := False;
      Synchronization.Release (Registry (Process).Data_Mutex);
   exception
      when Constraint_Error =>
         Marked := False;
   end Pop_VFork_Marker;

   procedure Set_VFork_Marker (Process : PID) is
   begin
      Synchronization.Seize (Registry (Process).Data_Mutex);
      Registry (Process).VFork_Mark := True;
      Synchronization.Release (Registry (Process).Data_Mutex);
   exception
      when Constraint_Error =>
         null;
   end Set_VFork_Marker;

   procedure Get_Exec_Marker (Process : PID; Marked : out Boolean) is
   begin
      Synchronization.Seize (Registry (Process).Data_Mutex);
      Marked := Registry (Process).Exec_Mark;
      Synchronization.Release (Registry (Process).Data_Mutex);
   exception
      when Constraint_Error =>
         Marked := False;
   end Get_Exec_Marker;

   procedure Set_Exec_Marker (Process : PID) is
   begin
      Synchronization.Seize (Registry (Process).Data_Mutex);
      Registry (Process).Exec_Mark := True;
      Synchronization.Release (Registry (Process).Data_Mutex);
   exception
      when Constraint_Error =>
         null;
   end Set_Exec_Marker;

   procedure Add_File
      (Process : PID;
       File    : File_Description_Acc;
       FD      : out Natural;
       Success : out Boolean;
       Start   : Natural := 0)
   is
      File_Limit   : Unsigned_64;
      Count_Of_FDs : Natural := 0;
   begin
      Synchronization.Seize (Registry (Process).Data_Mutex);

      FD      := 0;
      Success := False;

      for Ent of Registry (Process).File_Table.all loop
         if Ent.Description /= null then
            Count_Of_FDs := Count_Of_FDs + 1;
         end if;
      end loop;

      File_Limit := MAC.Get_Limit
         (Registry (Process).Perms, MAC.Opened_File_Limit).Soft_Limit;
      if Unsigned_64 (Count_Of_FDs) >= File_Limit then
         goto Cleanup;
      end if;

      for I in Start .. Registry (Process).File_Table'Last loop
         if Registry (Process).File_Table (I).Description = null then
            Registry (Process).File_Table (I).Description := File;
            FD      := I;
            Success := True;
            goto Cleanup;
         end if;
      end loop;

   <<Cleanup>>
      Synchronization.Release (Registry (Process).Data_Mutex);
   exception
      when Constraint_Error =>
         FD      := 0;
         Success := False;
   end Add_File;

   procedure Duplicate
      (F      : File_Description_Acc;
       Result : out File_Description_Acc)
   is
      pragma SPARK_Mode (Off);
   begin
      Synchronization.Seize (Description_Mutex);
      if F.Children_Count /= Natural'Last then
         F.Children_Count := F.Children_Count + 1;
         Result := F;
      else
         Result := null;
      end if;
      Synchronization.Release (Description_Mutex);
   exception
      when Constraint_Error =>
         Synchronization.Release (Description_Mutex);
         Result := null;
   end Duplicate;

   procedure Duplicate_FD_Table (Process, Target : PID) is
   begin
      Synchronization.Seize (Registry (Process).Data_Mutex);
      Synchronization.Seize (Registry (Target).Data_Mutex);

      for I in Registry (Process).File_Table'Range loop
         if not Registry (Process).File_Table (I).Close_On_Fork then
            Registry (Target).File_Table (I) :=
               Registry (Process).File_Table (I);
            if Registry (Process).File_Table (I).Description /= null then
               Duplicate
                  (Registry (Process).File_Table (I).Description,
                   Registry (Target).File_Table (I).Description);
            end if;
         end if;
      end loop;

      Synchronization.Release (Registry (Target).Data_Mutex);
      Synchronization.Release (Registry (Process).Data_Mutex);
   exception
      when Constraint_Error =>
         null;
   end Duplicate_FD_Table;

   function Map_Owner (Process : PID) return PID is
      Owner : PID := Process;
   begin
      while Registry (Owner).VFork_Mark and then
            Registry (Owner).Parent /= Error_PID
      loop
         Owner := Registry (Owner).Parent;
      end loop;
      return Owner;
   exception
      when Constraint_Error =>
         return Process;
   end Map_Owner;

   procedure Add_SHM_Attachment
      (Process : PID;
       Address : Unsigned_64;
       Segment : IPC.SHM.Segment_ID;
       Success : out Boolean)
   is
      Owner : constant PID := Map_Owner (Process);
   begin
      Success := False;
      Synchronization.Seize (Registry (Owner).Data_Mutex);
      for A of Registry (Owner).SHM_Attachments loop
         if A.Segment = IPC.SHM.Error_ID then
            A       := (Address, Segment);
            Success := True;
            exit;
         end if;
      end loop;
      Synchronization.Release (Registry (Owner).Data_Mutex);
   exception
      when Constraint_Error =>
         Success := False;
   end Add_SHM_Attachment;

   procedure Remove_SHM_Attachment
      (Process : PID;
       Address : Unsigned_64;
       Segment : out IPC.SHM.Segment_ID)
   is
      Owner : constant PID := Map_Owner (Process);
   begin
      Segment := IPC.SHM.Error_ID;
      Synchronization.Seize (Registry (Owner).Data_Mutex);
      for A of Registry (Owner).SHM_Attachments loop
         if A.Segment /= IPC.SHM.Error_ID and A.Address = Address then
            Segment := A.Segment;
            A       := (0, IPC.SHM.Error_ID);
            exit;
         end if;
      end loop;
      Synchronization.Release (Registry (Owner).Data_Mutex);
   exception
      when Constraint_Error =>
         Segment := IPC.SHM.Error_ID;
   end Remove_SHM_Attachment;

   procedure Duplicate_SHM_Attachments (Process, Target : PID) is
      Owner : constant PID := Map_Owner (Process);
   begin
      Synchronization.Seize (Registry (Owner).Data_Mutex);
      Registry (Target).SHM_Attachments := Registry (Owner).SHM_Attachments;
      for A of Registry (Target).SHM_Attachments loop
         if A.Segment /= IPC.SHM.Error_ID then
            IPC.SHM.Modify_Attachment (A.Segment, True);
         end if;
      end loop;
      Synchronization.Release (Registry (Owner).Data_Mutex);
   exception
      when Constraint_Error =>
         null;
   end Duplicate_SHM_Attachments;

   procedure Detach_All_SHM (Process : PID) is
   begin
      Synchronization.Seize (Registry (Process).Data_Mutex);
      for A of Registry (Process).SHM_Attachments loop
         if A.Segment /= IPC.SHM.Error_ID then
            IPC.SHM.Modify_Attachment (A.Segment, False);
            A := (0, IPC.SHM.Error_ID);
         end if;
      end loop;
      Synchronization.Release (Registry (Process).Data_Mutex);
   exception
      when Constraint_Error =>
         null;
   end Detach_All_SHM;

   procedure Close (F : in out File_Description_Acc) is
      procedure Free is new Ada.Unchecked_Deallocation
         (File_Description, File_Description_Acc);
      Is_Last : Boolean;
   begin
      if F = null then
         return;
      end if;

      --  Only the holder dropping the last reference closes, and it does so
      --  outside the lock.
      Synchronization.Seize (Description_Mutex);
      Is_Last := F.Children_Count = 0;
      if not Is_Last then
         F.Children_Count := F.Children_Count - 1;
      end if;
      Synchronization.Release (Description_Mutex);

      if Is_Last then
         case F.Description is
            when Description_Reader_FIFO => Close_Reader (F.Inner_Reader_FIFO);
            when Description_Writer_FIFO => Close_Writer (F.Inner_Writer_FIFO);
            when Description_Primary_PTY => Close (F.Inner_Primary_PTY);
            when Description_Secondary_PTY => Close (F.Inner_Secondary_PTY);
            when Description_Inode =>
               --  Locks belong to processes, and go when they close a
               --  descriptor for the file or exit, see Remove_File.
               null;
            when Description_Socket => Close (F.Inner_Socket);
         end case;
         Free (F);
      end if;
      F := null;
   exception
      when Constraint_Error =>
         F := null;
   end Close;

   procedure Get_File
      (Process : PID;
       FD      : Unsigned_64;
       File    : out File_Description_Acc)
   is
      Found : File_Description_Acc := null;
   begin
      File := null;
      Synchronization.Seize (Registry (Process).Data_Mutex);
      if FD <= Unsigned_64 (File_Arr'Last) then
         Found := Registry (Process).File_Table (Natural (FD)).Description;
      end if;
      if Found /= null then
         Duplicate (Found, File);
      end if;
      Synchronization.Release (Registry (Process).Data_Mutex);
   exception
      when Constraint_Error =>
         File := null;
   end Get_File;

   procedure Put_File (File : in out File_Description_Acc) is
   begin
      Close (File);
   end Put_File;

   procedure Get_FD_Flags
      (Process       : PID;
       FD            : Unsigned_64;
       Close_On_Exec : out Boolean;
       Close_On_Fork : out Boolean)
   is
   begin
      Synchronization.Seize (Registry (Process).Data_Mutex);
      if FD <= Unsigned_64 (File_Arr'Last) then
         Close_On_Exec :=
            Registry (Process).File_Table (Natural (FD)).Close_On_Exec;
         Close_On_Fork :=
            Registry (Process).File_Table (Natural (FD)).Close_On_Fork;
      else
         Close_On_Exec := False;
         Close_On_Fork := False;
      end if;
      Synchronization.Release (Registry (Process).Data_Mutex);
   exception
      when Constraint_Error =>
         Close_On_Exec := False;
         Close_On_Fork := False;
   end Get_FD_Flags;

   procedure Set_FD_Flags
      (Process       : PID;
       FD            : Unsigned_64;
       Close_On_Exec : Boolean;
       Close_On_Fork : Boolean)
   is
   begin
      Synchronization.Seize (Registry (Process).Data_Mutex);
      if FD <= Unsigned_64 (File_Arr'Last) then
         Registry (Process).File_Table (Natural (FD)).Close_On_Exec :=
            Close_On_Exec;
         Registry (Process).File_Table (Natural (FD)).Close_On_Fork :=
            Close_On_Fork;
      end if;
      Synchronization.Release (Registry (Process).Data_Mutex);
   exception
      when Constraint_Error =>
         null;
   end Set_FD_Flags;

   procedure Release_Locks (Process : PID; F : File_Description_Acc) is
   begin
      if F /= null and then F.Description = Description_Inode then
         IPC.FileLock.Release_Process_Locks
            (Process, F.Inner_Ino_FS, F.Inner_Ino);
      end if;
   exception
      when Constraint_Error =>
         null;
   end Release_Locks;

   procedure Remove_File
      (Process : PID;
       FD      : Unsigned_64;
       Success : out Boolean)
   is
   begin
      Synchronization.Seize (Registry (Process).Data_Mutex);
      Success := FD <= Unsigned_64 (File_Arr'Last) and then
         Registry (Process).File_Table (Natural (FD)).Description /= null;
      if Success then
         declare
            Ent : File_Descriptor renames
               Registry (Process).File_Table (Natural (FD));
         begin
            --  Closing any descriptor for a file takes the process's own
            --  locks on it away, even ones taken through another description.
            if Ent.Description.Description = Description_Inode then
               IPC.FileLock.Release_Process_Locks
                  (Process, Ent.Description.Inner_Ino_FS,
                   Ent.Description.Inner_Ino);
            end if;
            Close (Ent.Description);
            Ent.Close_On_Exec := False;
            Ent.Close_On_Fork := False;
         end;
      end if;
      Synchronization.Release (Registry (Process).Data_Mutex);
   exception
      when Constraint_Error =>
         Success := False;
   end Remove_File;

   procedure Flush_Files (Process : PID) is
   begin
      Synchronization.Seize (Registry (Process).Data_Mutex);
      for F of Registry (Process).File_Table.all loop
         if F.Description /= null then
            Close (F.Description);
         end if;
         F.Close_On_Exec := False;
         F.Close_On_Fork := False;
      end loop;
      IPC.FileLock.Release_Process_Locks (Process);
      Synchronization.Release (Registry (Process).Data_Mutex);
   exception
      when Constraint_Error =>
         null;
   end Flush_Files;

   procedure Flush_Exec_Files (Process : PID) is
   begin
      Synchronization.Seize (Registry (Process).Data_Mutex);
      for F of Registry (Process).File_Table.all loop
         if F.Description /= null and then F.Close_On_Exec then
            Release_Locks (Process, F.Description);
            Close (F.Description);
            F.Close_On_Exec := False;
            F.Close_On_Fork := False;
         end if;
      end loop;
      Synchronization.Release (Registry (Process).Data_Mutex);
   exception
      when Constraint_Error =>
         null;
   end Flush_Exec_Files;

   procedure Destroy_Machines (Process : PID) is
   begin
      Virtualization.Destroy_Owned (Convert (Process));
   end Destroy_Machines;

   procedure Set_Common_Map (Proc : PID; Map : Memory.MMU.Page_Table_Acc) is
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      Registry (Proc).Common_Map := Map;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         null;
   end Set_Common_Map;

   procedure Get_Common_Map (Proc : PID; Map : out Memory.MMU.Page_Table_Acc)
   is
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      Map := Registry (Proc).Common_Map;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         Map := null;
   end Get_Common_Map;

   procedure Get_Traced_Info
      (Process   : PID;
       Is_Traced : out Boolean;
       FD        : out Natural)
   is
   begin
      Synchronization.Seize (Registry (Process).Data_Mutex);
      Is_Traced := Registry (Process).Is_Traced;
      FD        := Registry (Process).Tracer_FD;
      Synchronization.Release (Registry (Process).Data_Mutex);
   exception
      when Constraint_Error =>
         Is_Traced := False;
         FD        := 0;
   end Get_Traced_Info;

   procedure Set_Traced_Info
      (Process   : PID;
       Is_Traced : Boolean;
       FD        : Natural)
   is
   begin
      Synchronization.Seize (Registry (Process).Data_Mutex);
      Registry (Process).Is_Traced := Is_Traced;
      Registry (Process).Tracer_FD := FD;
      Synchronization.Release (Registry (Process).Data_Mutex);
   exception
      when Constraint_Error =>
         null;
   end Set_Traced_Info;

   procedure Issue_Exit (Process : PID; Code : Unsigned_8) is
   begin
      Synchronization.Seize (Registry (Process).Data_Mutex);

      Registry (Process).Did_Exit    := True;
      Registry (Process).Signal_Exit := False;
      Registry (Process).Exit_Code   := Code;

      if Registry (Process).Parent /= Error_PID then
         Raise_Signal
            (Registry (Process).Parent, Signal_Child,
             (Origin_Exited, Unsigned_32 (Convert (Process)),
              Registry (Process).User, Unsigned_32 (Code), 0));
      end if;

      Synchronization.Release (Registry (Process).Data_Mutex);
   exception
      when Constraint_Error =>
         null;
   end Issue_Exit;

   procedure Issue_Exit (Process : PID; Sig : Signal) is
   begin
      Synchronization.Seize (Registry (Process).Data_Mutex);

      Registry (Process).Did_Exit     := True;
      Registry (Process).Signal_Exit  := True;
      Registry (Process).Which_Signal := Sig;

      if Registry (Process).Parent /= Error_PID then
         Raise_Signal
            (Registry (Process).Parent, Signal_Child,
             (Origin_Killed, Unsigned_32 (Convert (Process)),
              Registry (Process).User, Unsigned_32 (Signal'Enum_Rep (Sig)),
              0));
      end if;

      Synchronization.Release (Registry (Process).Data_Mutex);
   exception
      when Constraint_Error =>
         null;
   end Issue_Exit;

   procedure Check_Exit
      (Process    : PID;
       Did_Exit   : out Boolean;
       Code       : out Unsigned_8;
       Was_Signal : out Boolean;
       Sig        : out Signal)
   is
   begin
      Synchronization.Seize (Registry (Process).Data_Mutex);
      Did_Exit   := Registry (Process).Did_Exit;
      Code       := Registry (Process).Exit_Code;
      Was_Signal := Registry (Process).Signal_Exit;
      Sig        := Registry (Process).Which_Signal;
      Synchronization.Release (Registry (Process).Data_Mutex);
   exception
      when Constraint_Error =>
         Did_Exit   := False;
         Code       := 0;
         Was_Signal := False;
         Sig        := Signal_Abort;
   end Check_Exit;

   procedure Check_Children_Exit
      (Process     : PID;
       Exited_Proc : out PID;
       Did_Exit    : out Boolean;
       Code        : out Unsigned_8;
       Was_Signal  : out Boolean;
       Sig         : out Signal)
   is
   begin
      Did_Exit    := False;
      Exited_Proc := Error_PID;
      Code        := 0;
      Was_Signal  := False;
      Sig         := Signal_Abort;

      for I in Registry'Range loop
         if Registry (I) /= null and then Registry (I).Parent = Process then
            Synchronization.Seize (Registry (I).Data_Mutex);
            Exited_Proc := I;
            Did_Exit    := Registry (I).Did_Exit;
            Code        := Registry (I).Exit_Code;
            Was_Signal  := Registry (I).Signal_Exit;
            Sig         := Registry (I).Which_Signal;
            Synchronization.Release (Registry (I).Data_Mutex);
            exit when Did_Exit;
         end if;
      end loop;
   exception
      when Constraint_Error =>
         Did_Exit    := False;
         Exited_Proc := Error_PID;
         Code        := 0;
         Was_Signal  := False;
         Sig         := Signal_Abort;
   end Check_Children_Exit;

   procedure Check_Children_Group_Exit
      (Process     : PID;
       Group       : Unsigned_32;
       Exited_Proc : out PID;
       Did_Exit    : out Boolean;
       Code        : out Unsigned_8;
       Was_Signal  : out Boolean;
       Sig         : out Signal)
   is
   begin
      Did_Exit    := False;
      Exited_Proc := Error_PID;
      Code        := 0;
      Was_Signal  := False;
      Sig         := Signal_Abort;

      for I in Registry'Range loop
         if Registry (I) /= null          and then
            Registry (I).Parent = Process and then
            Registry (I).Process_Group = Group
         then
            Synchronization.Seize (Registry (I).Data_Mutex);
            Exited_Proc := I;
            Did_Exit    := Registry (I).Did_Exit;
            Code        := Registry (I).Exit_Code;
            Was_Signal  := Registry (I).Signal_Exit;
            Sig         := Registry (I).Which_Signal;
            Synchronization.Release (Registry (I).Data_Mutex);
            exit when Did_Exit;
         end if;
      end loop;
   exception
      when Constraint_Error =>
         Did_Exit    := False;
         Exited_Proc := Error_PID;
         Code        := 0;
         Was_Signal  := False;
         Sig         := Signal_Abort;
   end Check_Children_Group_Exit;

   procedure Reassign_Parent_To_Init (Process : PID) is
      Found : Boolean := False;
   begin
      for Proc of Registry.all loop
         if Proc /= null and then Proc.Parent = Process then
            Synchronization.Seize (Proc.Data_Mutex);
            Proc.Parent := 1;
            Synchronization.Release (Proc.Data_Mutex);
            Found := True;
         end if;
      end loop;

      --  Init may be waiting for children, and some of these may be done.
      if Found then
         Scheduler.Wake_Event (Get_Wait_Key (1));
      end if;
   exception
      when Constraint_Error =>
         null;
   end Reassign_Parent_To_Init;

   procedure Take_Kill_Turn (Success : out Boolean) is
   begin
      loop
         Synchronization.Seize (Kill_Mutex);
         Success   := not Kill_Busy;
         Kill_Busy := True;
         Synchronization.Release (Kill_Mutex);
         exit when Success or else Scheduler.Is_Doomed;
         Scheduler.Yield_If_Able;
      end loop;
   end Take_Kill_Turn;

   procedure Give_Kill_Turn is
   begin
      Synchronization.Seize (Kill_Mutex);
      Kill_Busy := False;
      Synchronization.Release (Kill_Mutex);
   end Give_Kill_Turn;

   procedure Drop_Address_Space (Proc : PID) is
      use type Memory.MMU.Page_Table_Acc;
      Map      : Memory.MMU.Page_Table_Acc;
      Is_VFork : Boolean;
      Taken    : Boolean;
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      Is_VFork := Registry (Proc).VFork_Mark;
      Map      := Registry (Proc).Common_Map;
      Registry (Proc).Common_Map := null;
      Synchronization.Release (Registry (Proc).Data_Mutex);

      if not Is_VFork and then Map /= null then
         Hand_Table_On (Map, Taken);
         if not Taken then
            Scheduler.Wait_For_Removed (Convert (Proc));
            Memory.MMU.Destroy_Table (Map);
         end if;
      end if;
   exception
      when Constraint_Error =>
         null;
   end Drop_Address_Space;

   procedure Hand_Table_On
      (Map   : Memory.MMU.Page_Table_Acc;
       Taken : out Boolean)
   is
      use type Memory.MMU.Page_Table_Acc;
   begin
      Taken := False;
      Synchronization.Seize (Registry_Mutex);
      for Proc of Registry.all loop
         if Proc /= null then
            Synchronization.Seize (Proc.Data_Mutex);
            if Proc.VFork_Mark and then Proc.Common_Map = Map then
               Proc.VFork_Mark := False;
               Taken := True;
            end if;
            Synchronization.Release (Proc.Data_Mutex);
            exit when Taken;
         end if;
      end loop;
      Synchronization.Release (Registry_Mutex);
   exception
      when Constraint_Error =>
         Synchronization.Release (Registry_Mutex);
   end Hand_Table_On;

   procedure Exit_Process (Process : PID; Killer : Signal) is
      Exiting_Ourselves : constant Boolean :=
         Process = Arch.Local.Get_Current_Process;
      Done : Boolean;
   begin
      --  Another process is taken down in turn, see Take_Kill_Turn.
      if not Exiting_Ourselves then
         Take_Kill_Turn (Done);
         if not Done then
            return;
         end if;
      end if;

      --  Take down every other thread first, unless another thread already
      --  does or an exec replacing this one is under way, which ends us.
      Flush_Threads (Process, True, Done);
      if not Done then
         if Exiting_Ourselves then
            Scheduler.Bail;
         end if;
         Give_Kill_Turn;
         return;
      end if;

      if Exiting_Ourselves then
         --  Switch to the kernel page table to make us immune to having it
         --  swept from under out feet by process cleanup.
         if not Memory.MMU.Make_Active (Memory.MMU.Kernel_Table) then
            Messages.Put_Line ("Could not switch table on thread exit");
         end if;

         Remove_Thread (Process, Arch.Local.Get_Current_Thread);
      end if;

      --  Inherit all our children to init, who will take care of them.
      Reassign_Parent_To_Init (Process);

      --  Remove all state but the return value and keep the zombie around
      --  until we are waited, the process's virtual machines first. A
      --  guest's memory is the process's, which goes below.
      Destroy_Machines (Process);
      Flush_Files (Process);
      Free (Registry (Process).File_Table);
      Detach_All_SHM (Process);
      Drop_Address_Space (Process);

      Registry (Process).Did_Exit     := True;
      Registry (Process).Signal_Exit  := True;
      Registry (Process).Which_Signal := Killer;

      if Registry (Process).Parent /= Error_PID then
         Raise_Signal (Registry (Process).Parent, Signal_Child);
      end if;

      if Exiting_Ourselves then
         Scheduler.Bail;
      end if;
      Give_Kill_Turn;
   exception
      when Constraint_Error =>
         if not Exiting_Ourselves then
            Give_Kill_Turn;
         end if;
         Messages.Put_Line ("Exception exiting process");
   end Exit_Process;

   procedure Exit_Process (Process : PID; Code : Unsigned_8) is
      Exiting_Ourselves : constant Boolean :=
         Process = Arch.Local.Get_Current_Process;
      Done : Boolean;
   begin
      --  Another process is taken down in turn, see Take_Kill_Turn.
      if not Exiting_Ourselves then
         Take_Kill_Turn (Done);
         if not Done then
            return;
         end if;
      end if;

      --  Take down every other thread first, unless another thread already
      --  does or an exec replacing this one is under way, which ends us.
      Flush_Threads (Process, True, Done);
      if not Done then
         if Exiting_Ourselves then
            Scheduler.Bail;
         end if;
         Give_Kill_Turn;
         return;
      end if;

      if Exiting_Ourselves then
         --  Switch to the kernel page table to make us immune to having it
         --  swept from under out feet by process cleanup.
         if not Memory.MMU.Make_Active (Memory.MMU.Kernel_Table) then
            Messages.Put_Line ("Could not switch table on thread exit");
         end if;

         Remove_Thread (Process, Arch.Local.Get_Current_Thread);
      end if;

      --  Inherit all our children to init, who will take care of them.
      Reassign_Parent_To_Init (Process);

      --  Remove all state but the return value and keep the zombie around
      --  until we are waited, the process's virtual machines first. A
      --  guest's memory is the process's, which goes below.
      Destroy_Machines (Process);
      Flush_Files (Process);
      Free (Registry (Process).File_Table);
      Detach_All_SHM (Process);
      Drop_Address_Space (Process);
      Issue_Exit (Process, Code);

      if Exiting_Ourselves then
         Scheduler.Bail;
      end if;
      Give_Kill_Turn;
   exception
      when Constraint_Error =>
         if not Exiting_Ourselves then
            Give_Kill_Turn;
         end if;
         Messages.Put_Line ("Exception exiting process");
   end Exit_Process;

   procedure Set_CWD
      (Proc : PID;
       FS   : VFS.FS_Handle;
       Ino  : VFS.File_Inode_Number)
   is
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      Registry (Proc).Current_Dir_FS  := FS;
      Registry (Proc).Current_Dir_Ino := Ino;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         null;
   end Set_CWD;

   procedure Get_CWD
      (Proc : PID;
       FS   : out VFS.FS_Handle;
       Ino  : out VFS.File_Inode_Number)
   is
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      FS  := Registry (Proc).Current_Dir_FS;
      Ino := Registry (Proc).Current_Dir_Ino;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         FS  := VFS.Error_Handle;
         Ino := 0;
   end Get_CWD;

   procedure Set_Root
      (Proc : PID;
       FS   : VFS.FS_Handle;
       Ino  : VFS.File_Inode_Number)
   is
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      Registry (Proc).Root_FS  := FS;
      Registry (Proc).Root_Ino := Ino;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         null;
   end Set_Root;

   procedure Get_Root
      (Proc : PID;
       FS   : out VFS.FS_Handle;
       Ino  : out VFS.File_Inode_Number)
   is
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      FS  := Registry (Proc).Root_FS;
      Ino := Registry (Proc).Root_Ino;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         FS  := VFS.Error_Handle;
         Ino := 0;
   end Get_Root;

   procedure Bump_Alloc_Base
      (P        : PID;
       Length   : Unsigned_64;
       Previous : out Unsigned_64)
   is
   begin
      Synchronization.Seize (Registry (P).Data_Mutex);
      Previous := Registry (P).Alloc_Base;
      Registry (P).Alloc_Base := Previous + Length;
      Synchronization.Release (Registry (P).Data_Mutex);
   exception
      when Constraint_Error =>
         Previous := 0;
   end Bump_Alloc_Base;

   procedure Get_User_Mapped_Size (P : PID; Size : out Unsigned_64) is
   begin
      Memory.MMU.Get_User_Mapped_Size (Registry (P).Common_Map, Size);
   exception
      when Constraint_Error =>
         Size := 0;
   end Get_User_Mapped_Size;

   procedure Get_Parent (Proc : PID; Parent : out PID) is
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      Parent := Registry (Proc).Parent;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         Parent := Error_PID;
   end Get_Parent;

   procedure Set_Parent (Proc : PID; Parent : PID) is
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      Registry (Proc).Parent := Parent;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         null;
   end Set_Parent;

   procedure Set_Identifier (Proc : PID; Name : String) is
      Length : Natural;
   begin
      if Name'Length > Max_Name_Length then
         Length := Max_Name_Length;
      else
         Length := Name'Length;
      end if;

      Synchronization.Seize (Registry (Proc).Data_Mutex);
      Registry (Proc).Identifier_Len           := Length;
      Registry (Proc).Identifier (1 .. Length) :=
         Name (Name'First .. Name'First + Length - 1);
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         null;
   end Set_Identifier;

   procedure Get_Identifier
      (Proc : PID;
       ID   : out String;
       Len  : out Natural)
   is
      Length : Natural;
   begin
      ID := [others => ' '];

      if ID'Length > Registry (Proc).Identifier_Len then
         Length := Registry (Proc).Identifier_Len;
      else
         Length := ID'Length;
      end if;

      Synchronization.Seize (Registry (Proc).Data_Mutex);
      ID (ID'First .. ID'First + Length - 1) :=
         Registry (Proc).Identifier (1 .. Length);
      Len := Length;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         ID  := [others => ' '];
         Len := 0;
   end Get_Identifier;

   procedure Get_UID (Proc : PID; UID : out Unsigned_32) is
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      UID := Registry (Proc).User;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         UID := 0;
   end Get_UID;

   procedure Set_UID (Proc : PID; UID : Unsigned_32) is
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      Registry (Proc).User := UID;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         null;
   end Set_UID;

   procedure Get_Effective_UID (Proc : PID; EUID : out Unsigned_32) is
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      EUID := Registry (Proc).Effective_User;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         EUID := 0;
   end Get_Effective_UID;

   procedure Set_Effective_UID (Proc : PID; EUID : Unsigned_32) is
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      Registry (Proc).Effective_User := EUID;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         null;
   end Set_Effective_UID;

   procedure Get_GID (Proc : PID; GID : out Unsigned_32) is
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      GID := Registry (Proc).Group;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         GID := 0;
   end Get_GID;

   procedure Set_GID (Proc : PID; GID : Unsigned_32) is
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      Registry (Proc).Group := GID;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         null;
   end Set_GID;

   procedure Get_Effective_GID (Proc : PID; EGID : out Unsigned_32) is
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      EGID := Registry (Proc).Effective_Group;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         EGID := 0;
   end Get_Effective_GID;

   procedure Set_Effective_GID (Proc : PID; EGID : Unsigned_32) is
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      Registry (Proc).Effective_Group := EGID;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         null;
   end Set_Effective_GID;

   procedure Get_PGID (Proc : PID; PGID : out Unsigned_32) is
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      PGID := Registry (Proc).Process_Group;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         PGID := 0;
   end Get_PGID;

   procedure Set_PGID (Proc : PID; PGID : Unsigned_32) is
   begin
      --  With Registry_Mutex held, see Create_Process.
      Synchronization.Seize (Registry_Mutex);
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      Registry (Proc).Process_Group := PGID;
      Synchronization.Release (Registry (Proc).Data_Mutex);
      Synchronization.Release (Registry_Mutex);
   exception
      when Constraint_Error =>
         Synchronization.Release (Registry_Mutex);
   end Set_PGID;

   procedure Get_Session_ID (Proc : PID; ID : out Unsigned_32) is
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      ID := Registry (Proc).Session_ID;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         ID := 0;
   end Get_Session_ID;

   procedure Create_Session (Proc : PID; Success : out Boolean) is
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      Success := Registry (Proc).Process_Group /= Unsigned_32 (Proc);
      if Success then
         Registry (Proc).Session_ID      := Unsigned_32 (Proc);
         Registry (Proc).Process_Group   := Unsigned_32 (Proc);
         Registry (Proc).Controlling_TTY := null;
      end if;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         Success := False;
   end Create_Session;

   procedure Get_Supplementary_Groups
      (Proc   : PID;
       Groups : out Supplementary_GID_Arr;
       Length : out Natural)
   is
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      if Groups'Length <= Max_Supplementary_Groups then
         Groups := Registry (Proc).SGroups (1 .. Groups'Length);
      else
         Groups (Groups'First .. Groups'First + Max_Supplementary_Groups - 1)
            := Registry (Proc).SGroups;
      end if;
      Length := Registry (Proc).SGroup_Count;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         Length := 0;
   end Get_Supplementary_Groups;

   procedure Set_Supplementary_Groups
      (Proc    : PID;
       Groups  : Supplementary_GID_Arr;
       Success : out Boolean)
   is
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      if Groups'Length > Max_Supplementary_Groups then
         Success := False;
      else
         Registry (Proc).SGroups (1 .. Groups'Length) := Groups;
         Registry (Proc).SGroup_Count := Groups'Length;
         Success := True;
      end if;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         Success := False;
   end Set_Supplementary_Groups;

   procedure Empty_Supplementary_Groups (Proc : PID) is
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      Registry (Proc).SGroup_Count := 0;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         null;
   end Empty_Supplementary_Groups;

   procedure Get_Umask (Proc : PID; Umask : out VFS.File_Mode) is
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      Umask := Registry (Proc).Umask;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         Umask := 0;
   end Get_Umask;

   procedure Set_Umask (Proc : PID; Umask : VFS.File_Mode) is
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      Registry (Proc).Umask := Umask;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         null;
   end Set_Umask;

   procedure Get_Thread_Mask
      (Thread : Scheduler.TID;
       Sig    : out Signal_Bitmap)
   is
      function C is new Ada.Unchecked_Conversion (Unsigned_38, Signal_Bitmap);
      Mask : Unsigned_64;
   begin
      Scheduler.Get_Masked_Signals (Thread, Mask);
      Sig := C (Unsigned_38 (Mask and 16#3F_FFFF_FFFF#));
   exception
      when Constraint_Error =>
         Sig := [others => False];
   end Get_Thread_Mask;

   function Has_Deliverable_Signal
      (Proc   : PID;
       Thread : Scheduler.TID;
       Masked : Unsigned_64) return Boolean
   is
      Idx     : constant Natural := Scheduler.Convert (Thread);
      Pending : Unsigned_64 := 0;
   begin
      --  Read with no lock at all: the caller may be the scheduler, from
      --  inside its own critical section, and a wait on this process's
      --  mutex would suspend the very thread whose sleep is being judged.
      if Registry = null or else Proc = Error_PID or else
         Registry (Proc) = null
      then
         return False;
      end if;
      Pending := Registry (Proc).Pending_Bits;

      --  What the thread has pending counts too, and only for it: a signal
      --  aimed at one thread must wake that thread and no other.
      if Thread_Sigs /= null and then Idx /= 0 then
         Pending := Pending or Thread_Sigs (Idx).Pending;
      end if;
      return (Pending and not Masked) /= 0;
   exception
      when Constraint_Error =>
         return False;
   end Has_Deliverable_Signal;

   procedure Clear_All_Thread_Signals is
   begin
      for I in Thread_Sigs'Range loop
         Thread_Sigs (I).Raised  := [others => False];
         Thread_Sigs (I).Origins := [others => Kernel_Origin];
         Thread_Sigs (I).Pending := 0;
      end loop;
   exception
      when Constraint_Error =>
         null;
   end Clear_All_Thread_Signals;

   procedure Clear_Thread_Signals (Thread : Scheduler.TID) is
      Idx : constant Natural := Scheduler.Convert (Thread);
   begin
      if Thread_Sigs /= null and then Idx /= 0 then
         Thread_Sigs (Idx).Raised  := [others => False];
         Thread_Sigs (Idx).Origins := [others => Kernel_Origin];
         Thread_Sigs (Idx).Pending := 0;
      end if;
   exception
      when Constraint_Error =>
         null;
   end Clear_Thread_Signals;

   procedure Absorb_Thread_Signals (Proc : PID; Thread : Scheduler.TID) is
      Idx : constant Natural := Scheduler.Convert (Thread);
   begin
      if Registry = null or else Proc = Error_PID or else
         Registry (Proc) = null or else Thread_Sigs = null or else Idx = 0
      then
         return;
      end if;

      Synchronization.Seize (Registry (Proc).Data_Mutex);
      for I in Registry (Proc).Raised_Signals'Range loop
         if Thread_Sigs (Idx).Raised (I) then
            --  A pending signal is not queued a second time, so one the
            --  process already has keeps the origin it was raised with.
            if not Registry (Proc).Raised_Signals (I) then
               Registry (Proc).Signal_Origins (I) :=
                  Thread_Sigs (Idx).Origins (I);
               Registry (Proc).Raised_Signals (I) := True;
               Registry (Proc).Pending_Bits :=
                  Registry (Proc).Pending_Bits or Bit_Of (I);
            end if;
            Thread_Sigs (Idx).Raised (I) := False;
         end if;
      end loop;
      Thread_Sigs (Idx).Pending := 0;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         null;
   end Absorb_Thread_Signals;

   procedure Take_Queued
      (Proc   : PID;
       Sig    : Signal;
       Origin : out Signal_Origin;
       Found  : out Boolean;
       More   : out Boolean)
   is
      --  The count is read into a local and written back rather than
      --  renamed: a renaming is elaborated in the declarative part, which no
      --  handler of this subprogram covers.
      Cnt : Natural;
   begin
      Origin := Kernel_Origin;
      Found  := False;
      More   := False;
      Cnt    := Registry (Proc).Queued_Count;

      for I in 1 .. Cnt loop
         if Registry (Proc).Queued_Signals (I).Sig = Sig then
            Origin := Registry (Proc).Queued_Signals (I).Origin;
            Found  := True;

            --  FIFO, so what is left keeps its order: the entries past the
            --  one taken move down one place.
            for J in I .. Cnt - 1 loop
               Registry (Proc).Queued_Signals (J) :=
                  Registry (Proc).Queued_Signals (J + 1);
            end loop;
            Cnt := Cnt - 1;
            Registry (Proc).Queued_Count := Cnt;
            exit;
         end if;
      end loop;

      if Found then
         for I in 1 .. Cnt loop
            if Registry (Proc).Queued_Signals (I).Sig = Sig then
               More := True;
               exit;
            end if;
         end loop;
      end if;
   exception
      when Constraint_Error =>
         Origin := Kernel_Origin;
         Found  := False;
         More   := False;
   end Take_Queued;

   procedure Drop_Queued (Proc : PID; Sig : Signal) is
      Cnt  : Natural;
      Kept : Natural := 0;
   begin
      Cnt := Registry (Proc).Queued_Count;
      for I in 1 .. Cnt loop
         if Registry (Proc).Queued_Signals (I).Sig /= Sig then
            Kept := Kept + 1;
            Registry (Proc).Queued_Signals (Kept) :=
               Registry (Proc).Queued_Signals (I);
         end if;
      end loop;
      Registry (Proc).Queued_Count := Kept;
   exception
      when Constraint_Error =>
         null;
   end Drop_Queued;

   procedure Queue_Signal
      (Proc    : PID;
       Sig     : Signal;
       Origin  : Signal_Origin;
       Success : out Boolean)
   is
      Has_Handler : Boolean;
      Pended      : Boolean := False;
      use System;
   begin
      Success := False;
      if Registry = null or else Proc = Error_PID or else
         Registry (Proc) = null
      then
         return;
      end if;

      --  The action is the process's: a queued signal whose default action
      --  ends the process ends it, as one from kill would, and one that is
      --  ignored is dropped rather than queued.
      if Sig = Signal_Kill then
         Success := True;
         Exit_Process (Proc, Signal_Kill);
         return;
      elsif Sig = Signal_Stop then
         --  XXX: Implement this.
         Success := True;
         return;
      end if;

      Synchronization.Seize (Registry (Proc).Data_Mutex);
      Has_Handler := Registry (Proc).Signal_Handlers (Sig).Handler_Addr
         /= System.Null_Address;
      if Registry (Proc).Signal_Handlers (Sig).Is_Ignored or else
         ((Sig = Signal_Child or Sig = Signal_Urgent) and then
          not Has_Handler)
      then
         --  Ignored, so nothing is pending and nothing is queued: the
         --  resources a queue entry would take are not spent either.
         Success := True;
      elsif Registry (Proc).Queued_Count = Max_Queued_Signals then
         Success := False;
      else
         Registry (Proc).Queued_Count := Registry (Proc).Queued_Count + 1;
         Registry (Proc).Queued_Signals (Registry (Proc).Queued_Count) :=
            (Sig, Origin);

         --  The origin kept beside the pending bit is the first occurrence's,
         --  which is what a reader that does not drain the queue sees.
         if not Registry (Proc).Raised_Signals (Sig) then
            Registry (Proc).Signal_Origins (Sig) := Origin;
         end if;
         Registry (Proc).Raised_Signals (Sig) := True;
         Registry (Proc).Pending_Bits :=
            Registry (Proc).Pending_Bits or Bit_Of (Sig);
         Success := True;
         Pended  := True;
      end if;
      Synchronization.Release (Registry (Proc).Data_Mutex);

      --  As for a raised one, see Raise_Signal.
      if Pended then
         Scheduler.Wake_Event (Get_Wait_Key (Proc));
         Scheduler.Wake_For_Signal (Convert (Proc), Scheduler.Error_TID);
      end if;
   exception
      when Constraint_Error =>
         Success := False;
   end Queue_Signal;

   procedure Accept_Signal
      (Proc   : PID;
       Thread : Scheduler.TID;
       Wanted : Signal_Bitmap;
       Sig    : out Signal;
       Origin : out Signal_Origin;
       Got    : out Boolean)
   is
      Idx   : constant Natural := Scheduler.Convert (Thread);
      Own   : constant Boolean := Thread_Sigs /= null and then Idx /= 0;
      Found : Boolean;
      More  : Boolean;
   begin
      Sig    := Signal_FP_Exception;
      Origin := Kernel_Origin;
      Got    := False;
      if Registry = null or else Proc = Error_PID or else
         Registry (Proc) = null
      then
         return;
      end if;

      Synchronization.Seize (Registry (Proc).Data_Mutex);

      --  The one order asked for is that the lowest-numbered pending
      --  realtime signal is taken first (POSIX.1-2024, sigwaitinfo), and the
      --  realtime signals are the last of this enumeration, so one scan in
      --  enumeration order satisfies it.
      for I in Registry (Proc).Raised_Signals'Range loop
         if Wanted (I) then
            if Own and then Thread_Sigs (Idx).Raised (I) then
               Sig    := I;
               Origin := Thread_Sigs (Idx).Origins (I);
               Got    := True;
               Thread_Sigs (Idx).Raised (I) := False;
               Thread_Sigs (Idx).Pending :=
                  Thread_Sigs (Idx).Pending and not Bit_Of (I);
               exit;
            elsif Registry (Proc).Raised_Signals (I) then
               Sig := I;
               Got := True;
               Take_Queued (Proc, I, Origin, Found, More);
               if not Found then
                  Origin := Registry (Proc).Signal_Origins (I);
               end if;
               if not More then
                  Registry (Proc).Raised_Signals (I) := False;
                  Registry (Proc).Pending_Bits :=
                     Registry (Proc).Pending_Bits and not Bit_Of (I);
               end if;
               exit;
            end if;
         end if;
      end loop;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         Sig    := Signal_FP_Exception;
         Origin := Kernel_Origin;
         Got    := False;
   end Accept_Signal;

   procedure Discard_Thread_Signal (Proc : PID; Sig : Signal) is
      Idx : Natural;
   begin
      if Thread_Sigs = null then
         return;
      end if;

      for Thread of Registry (Proc).Thread_List loop
         --  An empty slot holds Error_TID, which converts to 0, a number the
         --  table does not hold.
         Idx := Scheduler.Convert (Thread);
         if Idx /= 0 then
            Thread_Sigs (Idx).Raised (Sig) := False;
            Thread_Sigs (Idx).Pending :=
               Thread_Sigs (Idx).Pending and not Bit_Of (Sig);
         end if;
      end loop;
   exception
      when Constraint_Error =>
         null;
   end Discard_Thread_Signal;

   procedure Get_Pending_Signals
      (Proc   : PID;
       Thread : Scheduler.TID;
       Sig    : out Signal_Bitmap)
   is
      Idx  : constant Natural := Scheduler.Convert (Thread);
      Mask : Signal_Bitmap;
   begin
      Sig := [others => False];
      if Registry = null or else Proc = Error_PID or else
         Registry (Proc) = null or else Thread_Sigs = null or else Idx = 0
      then
         return;
      end if;
      Get_Thread_Mask (Thread, Mask);

      --  The signals pending on the process or the calling thread that are
      --  blocked from delivery to it (POSIX.1-2024, sigpending).
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      for I in Sig'Range loop
         Sig (I) := Mask (I) and
            (Registry (Proc).Raised_Signals (I) or
             Thread_Sigs (Idx).Raised (I));
      end loop;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         Sig := [others => False];
   end Get_Pending_Signals;

   procedure Set_Thread_Mask
      (Thread : Scheduler.TID;
       Sig    : Signal_Bitmap)
   is
      function C is new Ada.Unchecked_Conversion (Signal_Bitmap, Unsigned_38);
      Masked : Signal_Bitmap := Sig;
   begin
      --  Neither of these two can be blocked.
      Masked (Signal_Kill) := False;
      Masked (Signal_Stop) := False;
      Scheduler.Set_Masked_Signals (Thread, Unsigned_64 (C (Masked)));
   end Set_Thread_Mask;

   procedure Raise_Signal
      (Proc   : PID;
       Sig    : Signal;
       Origin : Signal_Origin := Kernel_Origin)
   is
      use System;
      Has_Handler : Boolean;
      Pended      : Boolean := False;
   begin
      if Sig = Signal_Kill then
         Exit_Process (Proc, Signal_Kill);
      elsif Sig = Signal_Stop then
         --  XXX: Implement this.
         null;
      else
         Synchronization.Seize (Registry (Proc).Data_Mutex);
         --  The default of SIGCHLD and SIGURG is to be ignored if not
         --  assigned.
         Has_Handler := Registry (Proc).Signal_Handlers (Sig).Handler_Addr
            /= System.Null_Address;
         if not Registry (Proc).Signal_Handlers (Sig).Is_Ignored and
            (Sig /= Signal_Child  or else Has_Handler) and
            (Sig /= Signal_Urgent or else Has_Handler)
         then
            --  A pending signal is not queued a second time, so it keeps
            --  the origin of the raise that made it pending.
            if not Registry (Proc).Raised_Signals (Sig) then
               Registry (Proc).Signal_Origins (Sig) := Origin;
            end if;
            Registry (Proc).Raised_Signals (Sig) := True;
            Registry (Proc).Pending_Bits :=
               Registry (Proc).Pending_Bits or Bit_Of (Sig);
            Pended := True;
         end if;
         Synchronization.Release (Registry (Proc).Data_Mutex);
         Scheduler.Wake_Event (Get_Wait_Key (Proc));

         --  A thread asleep, in a wait or not, has to get to the edge of its
         --  call for the signal to be taken, and it sleeps on a core that
         --  may be halted, or on none.
         if Pended then
            Scheduler.Wake_For_Signal (Convert (Proc), Scheduler.Error_TID);
         end if;
      end if;
   exception
      when Constraint_Error =>
         null;
   end Raise_Signal;

   function Get_Wait_Key (Proc : PID) return System.Address is
      function To_Key is new Ada.Unchecked_Conversion
         (Process_Data_Acc, System.Address);
   begin
      if Registry (Proc) = null then
         return System.Null_Address;
      else
         return To_Key (Registry (Proc));
      end if;
   exception
      when Constraint_Error =>
         return System.Null_Address;
   end Get_Wait_Key;

   procedure Raise_Signal
      (Thread : Scheduler.TID;
       Sig    : Signal;
       Origin : Signal_Origin;
       Found  : out Boolean)
   is
      use System;
      Num         : constant Natural := Scheduler.Get_Thread_Process (Thread);
      Idx         : constant Natural := Scheduler.Convert (Thread);
      Proc        : PID;
      Has_Handler : Boolean;
      Pended      : Boolean := False;
   begin
      Found := False;
      if Num = 0 or else Idx = 0 or else Registry = null or else
         Thread_Sigs = null
      then
         return;
      end if;
      Proc := Convert (Num);
      if Proc = Error_PID or else Registry (Proc) = null then
         return;
      end if;
      Found := True;

      --  The signal is the thread's and the action the process's: a default
      --  action that ends the process ends it however the signal was aimed
      --  (POSIX.1-2024, pthread_kill).
      if Sig = Signal_Kill then
         Exit_Process (Proc, Signal_Kill);
      elsif Sig = Signal_Stop then
         --  XXX: Implement this.
         null;
      else
         Synchronization.Seize (Registry (Proc).Data_Mutex);
         Has_Handler := Registry (Proc).Signal_Handlers (Sig).Handler_Addr
            /= System.Null_Address;
         if not Registry (Proc).Signal_Handlers (Sig).Is_Ignored and
            (Sig /= Signal_Child  or else Has_Handler) and
            (Sig /= Signal_Urgent or else Has_Handler)
         then
            --  A pending signal is not queued a second time, so it keeps
            --  the origin of the raise that made it pending.
            if not Thread_Sigs (Idx).Raised (Sig) then
               Thread_Sigs (Idx).Origins (Sig) := Origin;
            end if;
            Thread_Sigs (Idx).Raised (Sig) := True;
            Thread_Sigs (Idx).Pending :=
               Thread_Sigs (Idx).Pending or Bit_Of (Sig);
            Pended := True;
         end if;
         Synchronization.Release (Registry (Proc).Data_Mutex);

         --  As for one raised to the process, but for this thread alone.
         if Pended then
            Scheduler.Wake_For_Signal (Num, Thread);
         end if;
      end if;
   exception
      when Constraint_Error =>
         Found := False;
   end Raise_Signal;

   procedure Raise_Signal
      (Sig        : Signal;
       Sender_UID : Unsigned_32;
       Bypass_UID : Boolean;
       Group      : Unsigned_32;
       Origin     : Signal_Origin := Kernel_Origin)
   is
      Curr : constant PID := Arch.Local.Get_Current_Process;
      Tgt_Group, EUID, UID : Unsigned_32;
      Take_Ourselves : Boolean := False;
   begin
      for I in Registry'Range loop
         if Registry (I) /= null then
            Synchronization.Seize (Registry (I).Data_Mutex);
            Tgt_Group := Registry (I).Process_Group;
            EUID      := Registry (I).Effective_User;
            UID       := Registry (I).User;
            Synchronization.Release (Registry (I).Data_Mutex);

            if Tgt_Group = Group and
               (Bypass_UID or (EUID = Sender_UID or UID = Sender_UID))
            then
               --  Taking ourselves down never returns, so the rest of the
               --  group would be left unsignalled.
               if I = Curr then
                  Take_Ourselves := True;
               else
                  Raise_Signal (I, Sig, Origin);
               end if;
            end if;
         end if;
      end loop;

      if Take_Ourselves then
         Raise_Signal (Curr, Sig, Origin);
      end if;
   exception
      when Constraint_Error =>
         null;
   end Raise_Signal;

   procedure Raise_Signal
      (Process    : PID;
       Sig        : Signal;
       Sender_UID : Unsigned_32;
       Bypass_UID : Boolean;
       Origin     : Signal_Origin := Kernel_Origin)
   is
      EUID, UID : Unsigned_32;
   begin
      for I in Registry'Range loop
         if Registry (I) /= null and then I /= Process and then I /= 1 then
            Synchronization.Seize (Registry (I).Data_Mutex);
            EUID      := Registry (I).Effective_User;
            UID       := Registry (I).User;
            Synchronization.Release (Registry (I).Data_Mutex);

            if Bypass_UID or (EUID = Sender_UID or UID = Sender_UID) then
               Raise_Signal (I, Sig, Origin);
            end if;
         end if;
      end loop;
   exception
      when Constraint_Error =>
         null;
   end Raise_Signal;

   procedure Get_Signal_Handlers
      (Proc       : PID;
       Sig        : Signal;
       Is_Default : out Boolean;
       Is_Ignored : out Boolean;
       Handler    : out System.Address;
       Restorer   : out System.Address;
       Mask       : out Unsigned_64;
       Flags      : out Unsigned_32)
   is
      use System;
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      Handler    := Registry (Proc).Signal_Handlers (Sig).Handler_Addr;
      Is_Default := Handler = System.Null_Address;
      Is_Ignored := Registry (Proc).Signal_Handlers (Sig).Is_Ignored;
      Restorer   := Registry (Proc).Signal_Handlers (Sig).Restorer_Addr;
      Mask       := Registry (Proc).Signal_Handlers (Sig).Mask;
      Flags      := Registry (Proc).Signal_Handlers (Sig).Flags;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         Is_Default := False;
         Is_Ignored := False;
         Handler    := System.Null_Address;
         Restorer   := System.Null_Address;
         Mask       := 0;
         Flags      := 0;
   end Get_Signal_Handlers;

   procedure Set_Signal_Handlers
      (Proc       : PID;
       Sig        : Signal;
       Is_Default : Boolean;
       Is_Ignored : Boolean;
       Handler    : System.Address;
       Restorer   : System.Address;
       Mask       : Unsigned_64;
       Flags      : Unsigned_32;
       Success    : out Boolean)
   is
      use System;
   begin
      if Sig = Signal_Kill or else Sig = Signal_Stop then
         Success := False;
         return;
      end if;

      Synchronization.Seize (Registry (Proc).Data_Mutex);
      if Is_Default then
         Registry (Proc).Signal_Handlers (Sig) :=
            (Is_Ignored    => False,
             Handler_Addr  => System.Null_Address,
             Restorer_Addr => Restorer,
             Mask          => Mask,
             Flags         => Flags);

         --  As per POSIX, the default of these is to be ignored, so we are
         --  going to harcode the signal clearing.
         if Sig = Signal_Child or Sig = Signal_Urgent then
            Registry (Proc).Raised_Signals (Sig) := False;
            Registry (Proc).Pending_Bits :=
               Registry (Proc).Pending_Bits and not Bit_Of (Sig);
            Drop_Queued (Proc, Sig);
            Discard_Thread_Signal (Proc, Sig);
         end if;
      elsif Is_Ignored then
         Registry (Proc).Signal_Handlers (Sig) :=
            (Is_Ignored    => True,
             Handler_Addr  => System.Null_Address,
             Restorer_Addr => Restorer,
             Mask          => Mask,
             Flags         => Flags);
         Registry (Proc).Raised_Signals (Sig) := False;
         Registry (Proc).Pending_Bits :=
            Registry (Proc).Pending_Bits and not Bit_Of (Sig);

         --  A pending signal set to be ignored is discarded, with any values
         --  queued for it (POSIX.1-2024, XSH 2.4.3), and it may be pending on
         --  a thread rather than on the process.
         Drop_Queued (Proc, Sig);
         Discard_Thread_Signal (Proc, Sig);
      else
         Registry (Proc).Signal_Handlers (Sig) :=
            (Is_Ignored    => False,
             Handler_Addr  => Handler,
             Restorer_Addr => Restorer,
             Mask          => Mask,
             Flags         => Flags);
      end if;
      Synchronization.Release (Registry (Proc).Data_Mutex);
      Success := True;
   exception
      when Constraint_Error =>
         Success := False;
   end Set_Signal_Handlers;

   procedure Get_Raised_Signal_Actions
      (Proc     : PID;
       Thread   : Scheduler.TID;
       Masked   : Signal_Bitmap;
       Sig      : out Signal;
       Handler  : out System.Address;
       Restorer : out System.Address;
       No_Sig   : out Boolean;
       Sig_Mask : out Unsigned_64;
       Flags    : out Unsigned_32;
       Origin   : out Signal_Origin)
   is
      Idx : constant Natural := Scheduler.Convert (Thread);
      Own : constant Boolean := Thread_Sigs /= null and then Idx /= 0;
      Q_Found, Q_More : Boolean;
   begin
      Sig      := Signal_FP_Exception;
      Handler  := System.Null_Address;
      Restorer := System.Null_Address;
      No_Sig   := True;
      Sig_Mask := 0;
      Flags    := 0;
      Origin   := Kernel_Origin;

      Synchronization.Seize (Registry (Proc).Data_Mutex);

      --  What is aimed at this thread comes first: a signal sent to the
      --  process may be taken by any thread that does not block it, so
      --  taking the thread's own set first is what keeps a pthread_kill
      --  from being answered by a different thread.
      if Own then
         for I in Registry (Proc).Raised_Signals'Range loop
            if not Masked (I) and Thread_Sigs (Idx).Raised (I) then
               Sig      := I;
               Handler  := Registry (Proc).Signal_Handlers (I).Handler_Addr;
               Restorer := Registry (Proc).Signal_Handlers (I).Restorer_Addr;
               Sig_Mask := Registry (Proc).Signal_Handlers (I).Mask;
               Flags    := Registry (Proc).Signal_Handlers (I).Flags;
               Origin   := Thread_Sigs (Idx).Origins (I);
               No_Sig   := False;

               Thread_Sigs (Idx).Raised (I) := False;
               Thread_Sigs (Idx).Pending :=
                  Thread_Sigs (Idx).Pending and not Bit_Of (I);
               exit;
            end if;
         end loop;
      end if;

      if No_Sig then
         for I in Registry (Proc).Raised_Signals'Range loop
            if not Masked (I) and Registry (Proc).Raised_Signals (I) then
               Sig      := I;
               Handler  := Registry (Proc).Signal_Handlers (I).Handler_Addr;
               Restorer := Registry (Proc).Signal_Handlers (I).Restorer_Addr;
               Sig_Mask := Registry (Proc).Signal_Handlers (I).Mask;
               Flags    := Registry (Proc).Signal_Handlers (I).Flags;
               No_Sig   := False;

               --  A queued occurrence carries its own siginfo and is taken
               --  in turn; the signal stays pending while another is queued
               --  behind it (POSIX.1-2024, XSH 2.4.2).
               Take_Queued (Proc, I, Origin, Q_Found, Q_More);
               if not Q_Found then
                  Origin := Registry (Proc).Signal_Origins (I);
               end if;
               if not Q_More then
                  Registry (Proc).Raised_Signals (I) := False;
                  Registry (Proc).Pending_Bits :=
                     Registry (Proc).Pending_Bits and not Bit_Of (I);
               end if;
               exit;
            end if;
         end loop;
      end if;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         Sig      := Signal_FP_Exception;
         Handler  := System.Null_Address;
         Restorer := System.Null_Address;
         No_Sig   := True;
   end Get_Raised_Signal_Actions;

   procedure Get_Default_Policy (Proc : PID; Pol : out Scheduler.Policy) is
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      Pol := Registry (Proc).Pol;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         Pol := Scheduler.Policy_Other;
   end Get_Default_Policy;

   procedure Set_Default_Policy (Proc : PID; Pol : Scheduler.Policy) is
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      Registry (Proc).Pol := Pol;
      for Thread of Registry (Proc).Thread_List loop
         if Thread /= Error_TID then
            Scheduler.Set_Policy (Thread, Pol);
         end if;
      end loop;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         null;
   end Set_Default_Policy;

   procedure Get_Priority (Proc : PID; Prio : out Scheduler.Priority) is
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      Prio := Registry (Proc).Prio;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         Prio := Scheduler.Default_Priority;
   end Get_Priority;

   procedure Set_Priority (Proc : PID; Prio : Scheduler.Priority) is
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      Registry (Proc).Prio := Prio;
      for Thread of Registry (Proc).Thread_List loop
         if Thread /= Error_TID then
            Scheduler.Set_Priority (Thread, Prio);
         end if;
      end loop;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         null;
   end Set_Priority;

   procedure Get_RR_Interval (Proc : PID; Sec, NS : out Unsigned_64) is
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      Sec := Registry (Proc).RR_Sec;
      NS  := Registry (Proc).RR_NS;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         Sec := 0;
         NS  := 0;
   end Get_RR_Interval;

   procedure Set_RR_Interval (Proc : PID; Sec, NS : Unsigned_64) is
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      Registry (Proc).RR_Sec := Sec;
      Registry (Proc).RR_NS  := NS;
      for Thread of Registry (Proc).Thread_List loop
         if Thread /= Error_TID then
            Scheduler.Set_RR_Interval (Thread, Sec, NS);
         end if;
      end loop;
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         null;
   end Set_RR_Interval;

   function Convert (Proc : PID) return Natural is
   begin
      return Natural (Proc);
   end Convert;

   function Convert (Proc : Natural) return PID is
   begin
      if Proc /= 0 and then Proc <= Max_Process_Count and then
         Registry (PID (Proc)) /= null
      then
         return PID (Proc);
      else
         return Error_PID;
      end if;
   exception
      when Constraint_Error =>
         return Error_PID;
   end Convert;
   ----------------------------------------------------------------------------
   function Get_Enforcement (Proc : PID) return MAC.Enforcement is
   begin
      return MAC.Get_Enforcement (Registry (Proc).Perms);
   exception
      when Constraint_Error =>
         return MAC.Deny_And_Scream;
   end Get_Enforcement;

   procedure Set_Enforcement (Proc : PID; Act : MAC.Enforcement) is
   begin
      MAC.Set_Enforcement (Registry (Proc).Perms, Act);
   exception
      when Constraint_Error =>
         null;
   end Set_Enforcement;

   function Get_Capabilities (Proc : PID) return MAC.Capabilities is
   begin
      return MAC.Get_Capabilities (Registry (Proc).Perms);
   exception
      when Constraint_Error =>
         return (others => False);
   end Get_Capabilities;

   procedure Set_Capabilities (Proc : PID; Caps : MAC.Capabilities) is
   begin
      MAC.Set_Capabilities (Registry (Proc).Perms, Caps);
   exception
      when Constraint_Error =>
         null;
   end Set_Capabilities;

   function Check_Permissions
      (Proc : PID;
       FS   : VFS.FS_Handle;
       Ino  : VFS.File_Inode_Number) return MAC.Permissions
   is
   begin
      return MAC.Check_Permissions (Registry (Proc).Perms, FS, Ino);
   exception
      when Constraint_Error =>
         return (others => False);
   end Check_Permissions;

   procedure Add_Entity
      (Proc   : PID;
       FS     : VFS.FS_Handle;
       Ino    : VFS.File_Inode_Number;
       Perms  : MAC.Permissions;
       Status : out MAC.Addition_Status)
   is
   begin
      Synchronization.Seize (Registry (Proc).Data_Mutex);
      MAC.Add_Entity (Registry (Proc).Perms, FS, Ino, Perms, Status);
      Synchronization.Release (Registry (Proc).Data_Mutex);
   exception
      when Constraint_Error =>
         Status := MAC.Is_Conflicting;
   end Add_Entity;

   function Get_Limit
      (Proc     : PID;
       Resource : MAC.Limit_Type) return MAC.Limit_Value
   is
   begin
      return MAC.Get_Limit (Registry (Proc).Perms, Resource);
   exception
      when Constraint_Error =>
         return (0, 0);
   end Get_Limit;

   procedure Set_Limit
      (Proc      : PID;
       Resource  : MAC.Limit_Type;
       Limit     : MAC.Limit_Value;
       Could_Set : out Boolean)
   is
   begin
      MAC.Set_Limit (Registry (Proc).Perms, Resource, Limit, Could_Set);
   exception
      when Constraint_Error =>
         Could_Set := False;
   end Set_Limit;
end Userland.Process;
