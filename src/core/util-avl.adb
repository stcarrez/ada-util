-----------------------------------------------------------------------
--  avl - AVL tree container with expiration queue
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------
with Ada.Unchecked_Deallocation;

package body Util.AVL is

   use type Ada.Calendar.Time;

   procedure Free is
     new Ada.Unchecked_Deallocation (Object => Node_Type,
                                     Name   => Node_Access);

   --  ------------------------------
   --  Expiration queue (doubly linked list of nodes)
   --  ------------------------------

   --  Append the node at the rear of the expiration queue.
   procedure Link_Rear (Container : in out Map;
                       Node      : in Node_Access);

   procedure Link_Rear (Container : in out Map;
                       Node      : in Node_Access) is
   begin
      Node.Prev_Expire := Container.Last_Expire;
      Node.Next_Expire := null;
      if Container.Last_Expire /= null then
         Container.Last_Expire.Next_Expire := Node;
      else
         Container.First_Expire := Node;
      end if;
      Container.Last_Expire := Node;
   end Link_Rear;

   --  Remove the node from the expiration queue.
   procedure Unlink (Container : in out Map;
                     Node      : in Node_Access);

   procedure Unlink (Container : in out Map;
                     Node      : in Node_Access) is
   begin
      if Node.Prev_Expire /= null then
         Node.Prev_Expire.Next_Expire := Node.Next_Expire;
      else
         Container.First_Expire := Node.Next_Expire;
      end if;
      if Node.Next_Expire /= null then
         Node.Next_Expire.Prev_Expire := Node.Prev_Expire;
      else
         Container.Last_Expire := Node.Prev_Expire;
      end if;
      Node.Prev_Expire := null;
      Node.Next_Expire := null;
   end Unlink;

   --  ------------------------------
   --  AVL rotations
   --  ------------------------------
   --  The balance is height (Left) - height (Right), in -2 .. +2.
   --  The parent links are maintained by the rotations; the caller is
   --  responsible for linking the returned root to its parent.

   --  Rotate right, used when the left subtree is too heavy (Balance = +2).
   function Rotate_Right (Node : Node_Access) return Node_Access;

   function Rotate_Right (Node : Node_Access) return Node_Access is
      B          : constant Node_Access := Node.Left;
      Old_Parent : constant Node_Access := Node.Parent;
   begin
      if B.Balance >= 0 then
         --  LL case (B.Balance = +1 after insert, 0 after delete).
         Node.Left := B.Right;
         if B.Right /= null then
            B.Right.Parent := Node;
         end if;
         B.Right      := Node;
         Node.Parent  := B;
         B.Parent     := Old_Parent;
         if B.Balance = +1 then
            Node.Balance := 0;
            B.Balance    := 0;
         else
            Node.Balance := +1;
            B.Balance    := -1;
         end if;
         return B;
      else
         --  LR case (B.Balance = -1): double rotation.
         declare
            C : constant Node_Access := B.Right;
         begin
            B.Right := C.Left;
            if C.Left /= null then
               C.Left.Parent := B;
            end if;
            Node.Left := C.Right;
            if C.Right /= null then
               C.Right.Parent := Node;
            end if;
            C.Left       := B;
            B.Parent     := C;
            C.Right      := Node;
            Node.Parent  := C;
            C.Parent     := Old_Parent;
            if C.Balance = +1 then
               Node.Balance := -1;
               B.Balance    := 0;
            elsif C.Balance = -1 then
               Node.Balance := 0;
               B.Balance    := +1;
            else
               Node.Balance := 0;
               B.Balance    := 0;
            end if;
            C.Balance := 0;
            return C;
         end;
      end if;
   end Rotate_Right;

   --  Rotate left, used when the right subtree is too heavy (Balance = -2).
   function Rotate_Left (Node : Node_Access) return Node_Access;

   function Rotate_Left (Node : Node_Access) return Node_Access is
      B          : constant Node_Access := Node.Right;
      Old_Parent : constant Node_Access := Node.Parent;
   begin
      if B.Balance <= 0 then
         --  RR case (B.Balance = -1 after insert, 0 after delete).
         Node.Right := B.Left;
         if B.Left /= null then
            B.Left.Parent := Node;
         end if;
         B.Left       := Node;
         Node.Parent  := B;
         B.Parent     := Old_Parent;
         if B.Balance = -1 then
            Node.Balance := 0;
            B.Balance    := 0;
         else
            Node.Balance := -1;
            B.Balance    := +1;
         end if;
         return B;
      else
         --  RL case (B.Balance = +1): double rotation.
         declare
            C : constant Node_Access := B.Left;
         begin
            B.Left      := C.Right;
            if C.Right /= null then
               C.Right.Parent := B;
            end if;
            Node.Right  := C.Left;
            if C.Left /= null then
               C.Left.Parent := Node;
            end if;
            C.Left      := Node;
            Node.Parent := C;
            C.Right     := B;
            B.Parent    := C;
            C.Parent    := Old_Parent;
            if C.Balance = -1 then
               Node.Balance := +1;
               B.Balance    := 0;
            elsif C.Balance = +1 then
               Node.Balance := 0;
               B.Balance    := -1;
            else
               Node.Balance := 0;
               B.Balance    := 0;
            end if;
            C.Balance := 0;
            return C;
         end;
      end if;
   end Rotate_Left;

   --  ------------------------------
   --  Rebalance after a deletion
   --  ------------------------------

   --  Walk up from N (the parent of the subtree that shrunk on the side
   --  given by Left_Side) and rebalance the AVL tree.
   procedure Rebalance_After_Delete (Container : in out Map;
                                    N         : Node_Access;
                                    Left_Side : Boolean);

   procedure Rebalance_After_Delete (Container : in out Map;
                                    N         : Node_Access;
                                    Left_Side : Boolean) is
      Cur : Node_Access := N;
      LS  : Boolean := Left_Side;
   begin
      while Cur /= null loop
         if LS then
            --  The left subtree of Cur shrunk: the balance decreases.
            case Cur.Balance is
               when +1 =>
                  Cur.Balance := 0;
                  declare
                     P : constant Node_Access := Cur.Parent;
                  begin
                     if P = null then return; end if;
                     LS  := P.Left = Cur;
                     Cur := P;
                  end;
               when 0 =>
                  Cur.Balance := -1;
                  return;
               when -1 =>
                  declare
                     P        : constant Node_Access := Cur.Parent;
                     RB       : constant Balance_Type := Cur.Right.Balance;
                     New_Root : constant Node_Access := Rotate_Left (Cur);
                  begin
                     if P = null then
                        Container.Root := New_Root;
                        New_Root.Parent := null;
                     elsif P.Left = Cur then
                        P.Left := New_Root;
                     else
                        P.Right := New_Root;
                     end if;
                     if RB = 0 then
                        return;
                     end if;
                     if P = null then return; end if;
                     LS  := P.Left = New_Root;
                     Cur := P;
                  end;
               when others =>
                  return;
            end case;
         else
            --  The right subtree of Cur shrunk: the balance increases.
            case Cur.Balance is
               when -1 =>
                  Cur.Balance := 0;
                  declare
                     P : constant Node_Access := Cur.Parent;
                  begin
                     if P = null then return; end if;
                     LS  := P.Left = Cur;
                     Cur := P;
                  end;
               when 0 =>
                  Cur.Balance := +1;
                  return;
               when +1 =>
                  declare
                     P        : constant Node_Access := Cur.Parent;
                     LB       : constant Balance_Type := Cur.Left.Balance;
                     New_Root : constant Node_Access := Rotate_Right (Cur);
                  begin
                     if P = null then
                        Container.Root := New_Root;
                        New_Root.Parent := null;
                     elsif P.Left = Cur then
                        P.Left := New_Root;
                     else
                        P.Right := New_Root;
                     end if;
                     if LB = 0 then
                        return;
                     end if;
                     if P = null then return; end if;
                     LS  := P.Left = New_Root;
                     Cur := P;
                  end;
               when others =>
                  return;
            end case;
         end if;
      end loop;
   end Rebalance_After_Delete;

   --  ------------------------------
   --  AVL insert
   --  ------------------------------

   --  Insert the key/element in the tree rooted at Node.
   --  Returns the new root.  Exists is set when the key was already present
   --  (the element is replaced).  Created holds the new node when inserted.
   function Insert_Node (Node    : in out Node_Access;
                        Key     : in Key_Type;
                        Element : in Element_Type;
                        Exists  : out Boolean;
                        Created : out Node_Access;
                        Grew    : out Boolean) return Node_Access;

   function Insert_Node (Node    : in out Node_Access;
                        Key     : in Key_Type;
                        Element : in Element_Type;
                        Exists  : out Boolean;
                        Created : out Node_Access;
                        Grew    : out Boolean) return Node_Access is
   begin
      if Node = null then
         Exists  := False;
         Grew    := True;
         Created := new Node_Type'(Parent      => null,
                                   Left        => null,
                                   Right       => null,
                                   Next_Expire => null,
                                   Prev_Expire => null,
                                   Expiration  => Ada.Calendar.Clock,
                                   Balance     => 0,
                                   Key         => Key,
                                   Element     => Element);
         return Created;
      elsif Key = Node.Key then
         Exists       := True;
         Grew         := False;
         Created      := null;
         Node.Element := Element;
         return Node;
      elsif Key < Node.Key then
         Node.Left := Insert_Node (Node.Left, Key, Element, Exists, Created, Grew);
         if Node.Left /= null then
            Node.Left.Parent := Node;
         end if;
         if Grew then
            case Node.Balance is
               when  0 => Node.Balance := +1;
               when +1 =>
                  Node := Rotate_Right (Node);
                  Grew := False;
               when -1 => Node.Balance := 0; Grew := False;
               when others => Grew := False;
            end case;
         end if;
         return Node;
      else
         Node.Right := Insert_Node (Node.Right, Key, Element, Exists, Created, Grew);
         if Node.Right /= null then
            Node.Right.Parent := Node;
         end if;
         if Grew then
            case Node.Balance is
               when  0 => Node.Balance := -1;
               when -1 =>
                  Node := Rotate_Left (Node);
                  Grew := False;
               when +1 => Node.Balance := 0; Grew := False;
               when others => Grew := False;
            end case;
         end if;
         return Node;
      end if;
   end Insert_Node;

   --  ------------------------------
   --  AVL delete by node
   --  ------------------------------

   --  Remove the given node from the tree and from the expiration queue.
   procedure Remove_Node (Container : in out Map;
                          Target    : in out Node_Access);

   procedure Remove_Node (Container : in out Map;
                          Target    : in out Node_Access) is
   begin
      Container.Count := Container.Count - 1;
      Unlink (Container, Target);
      if Target.Left /= null and then Target.Right /= null then
         --  Two children: move the in-order successor content into the node,
         --  put the node at the successor position in the expiration queue,
         --  and remove the successor node from the tree.
         declare
            S : Node_Access := Target.Right;
         begin
            while S.Left /= null loop
               S := S.Left;
            end loop;
            Target.Key        := S.Key;
            Target.Element    := S.Element;
            Target.Expiration := S.Expiration;
            if S.Prev_Expire /= null then
               S.Prev_Expire.Next_Expire := Target;
            else
               Container.First_Expire := Target;
            end if;
            if S.Next_Expire /= null then
               S.Next_Expire.Prev_Expire := Target;
            else
               Container.Last_Expire := Target;
            end if;
            Target.Prev_Expire := S.Prev_Expire;
            Target.Next_Expire := S.Next_Expire;

            declare
               P     : constant Node_Access := S.Parent;
               R     : constant Node_Access := S.Right;
               Start : Node_Access;
               LS    : Boolean;
            begin
               --  S has no left child: replace S by its right child.
               if P = Target then
                  Target.Right := R;
                  if R /= null then
                     R.Parent := Target;
                  end if;
                  Start := Target;
                  LS    := False;
               else
                  P.Left := R;
                  if R /= null then
                     R.Parent := P;
                  end if;
                  Start := P;
                  LS    := True;
               end if;
               Free (S);
               Rebalance_After_Delete (Container, Start, LS);
            end;
         end;
      else
         --  Zero or one child: replace the node by its child.
         declare
            Child : constant Node_Access
              := (if Target.Left /= null then Target.Left else Target.Right);
            P     : constant Node_Access := Target.Parent;
         begin
            if P = null then
               Container.Root := Child;
               if Child /= null then
                  Child.Parent := null;
               end if;
            elsif P.Left = Target then
               P.Left := Child;
               if Child /= null then
                  Child.Parent := P;
               end if;
               Rebalance_After_Delete (Container, P, True);
            else
               P.Right := Child;
               if Child /= null then
                  Child.Parent := P;
               end if;
               Rebalance_After_Delete (Container, P, False);
            end if;
            Free (Target);
         end;
      end if;
   end Remove_Node;

   --  Find the node with the given key.
   function Find_Node (Node : Node_Access;
                      Key  : Key_Type) return Node_Access;

   function Find_Node (Node : Node_Access;
                      Key  : Key_Type) return Node_Access is
   begin
      if Node = null or else Key = Node.Key then
         return Node;
      elsif Key < Node.Key then
         return Find_Node (Node.Left, Key);
      else
         return Find_Node (Node.Right, Key);
      end if;
   end Find_Node;

   --  ------------------------------
   --  Insert in the AVL container the element associated with the key.
   --  The element is added at the rear of the expiration queue.
   --  ------------------------------
   procedure Insert (Container : in out Map;
                     Key       : in Key_Type;
                     Element   : in Element_Type) is
      Exists  : Boolean;
      Created : Node_Access;
      Grew    : Boolean;
   begin
      Container.Root := Insert_Node (Container.Root, Key, Element, Exists, Created, Grew);
      if Container.Root /= null then
         Container.Root.Parent := null;
      end if;
      if not Exists then
         Container.Count := Container.Count + 1;
         Link_Rear (Container, Created);
      end if;
   end Insert;

   --  ------------------------------
   --  Remove all the elements from the container.
   --  ------------------------------
   procedure Clear (Container : in out Map) is
      procedure Free_Tree (Node : in out Node_Access);

      procedure Free_Tree (Node : in out Node_Access) is
      begin
         if Node = null then
            return;
         end if;
         Free_Tree (Node.Left);
         Free_Tree (Node.Right);
         Free (Node);
      end Free_Tree;
   begin
      Free_Tree (Container.Root);
      Container.Root         := null;
      Container.First_Expire := null;
      Container.Last_Expire  := null;
      Container.Count        := 0;
   end Clear;

   --  ------------------------------
   --  Remove all the elements when the map is finalized.
   --  ------------------------------
   overriding
   procedure Finalize (Container : in out Map) is
   begin
      Clear (Container);
   end Finalize;

   --  ------------------------------
   --  Remove from the AVL container the element with the given key.
   --  ------------------------------
   procedure Remove (Container : in out Map;
                     Key       : in Key_Type) is
      Node : Node_Access := Find_Node (Container.Root, Key);
   begin
      if Node /= null then
         Remove_Node (Container, Node);
      end if;
   end Remove;

   --  ------------------------------
   --  Find the position of the element in the container.
   --  ------------------------------
   function Find (Container : in Map;
                  Key       : in Key_Type) return Cursor is
   begin
      return Cursor'(Pos => Find_Node (Container.Root, Key));
   end Find;

   --  ------------------------------
   --  Returns the number of elements in the container.
   --  ------------------------------
   function Length (Container : in Map) return Natural is
   begin
      return Container.Count;
   end Length;

   --  ------------------------------
   --  Returns true if the container has an element with the given key.
   --  ------------------------------
   function Contains (Container : in Map;
                      Key       : in Key_Type) return Boolean is
   begin
      return Find_Node (Container.Root, Key) /= null;
   end Contains;

   --  ------------------------------
   --  Returns a cursor to the first element (smallest key).
   --  ------------------------------
   function First (Container : in Map) return Cursor is
      Node : Node_Access := Container.Root;
   begin
      if Node = null then
         return Cursor'(Pos => null);
      end if;
      while Node.Left /= null loop
         Node := Node.Left;
      end loop;
      return Cursor'(Pos => Node);
   end First;

   --  ------------------------------
   --  Returns a cursor to the last element (greatest key).
   --  ------------------------------
   function Last (Container : in Map) return Cursor is
      Node : Node_Access := Container.Root;
   begin
      if Node = null then
         return Cursor'(Pos => null);
      end if;
      while Node.Right /= null loop
         Node := Node.Right;
      end loop;
      return Cursor'(Pos => Node);
   end Last;

   --  ------------------------------
   --  Returns true if the cursor holds an element.
   --  ------------------------------
   function Has_Element (Position : in Cursor) return Boolean is
   begin
      return Position.Pos /= null;
   end Has_Element;

   --  ------------------------------
   --  Returns the element pointed to by the cursor.
   --  ------------------------------
   function Element (Position : in Cursor) return Element_Type is
   begin
      return Position.Pos.Element;
   end Element;

   --  ------------------------------
   --  Returns a cursor to the next element in key order.
   --  ------------------------------
   procedure Next (Position : in out Cursor) is
      Node : Node_Access := Position.Pos;
   begin
      if Node = null then
         return;
      end if;
      if Node.Right /= null then
         Node := Node.Right;
         while Node.Left /= null loop
            Node := Node.Left;
         end loop;
         Position.Pos := Node;
         return;
      end if;
      --  No right subtree: walk up until we come from a left child.
      declare
         P : Node_Access := Node.Parent;
      begin
         while P /= null and then P.Right = Node loop
            Node := P;
            P    := P.Parent;
         end loop;
         Position.Pos := P;
      end;
   end Next;

   --  ------------------------------
   --  Returns a cursor to the previous element in key order.
   --  ------------------------------
   procedure Previous (Position : in out Cursor) is
      Node : Node_Access := Position.Pos;
   begin
      if Node = null then
         return;
      end if;
      if Node.Left /= null then
         Node := Node.Left;
         while Node.Right /= null loop
            Node := Node.Right;
         end loop;
         Position.Pos := Node;
         return;
      end if;
      --  No left subtree: walk up until we come from a right child.
      declare
         P : Node_Access := Node.Parent;
      begin
         while P /= null and then P.Left = Node loop
            Node := P;
            P    := P.Parent;
         end loop;
         Position.Pos := P;
      end;
   end Previous;

   --  ------------------------------
   --  Touch the element pointed to by the cursor in the map.
   --  The element is moved at rear of the expiration queue.
   --  ------------------------------
   procedure Touch (Container : in out Map;
                    Position  : in Cursor;
                    Date      : in Ada.Calendar.Time) is
   begin
      if Position.Pos /= null then
         Position.Pos.Expiration := Date;
         Unlink (Container, Position.Pos);
         Link_Rear (Container, Position.Pos);
      end if;
   end Touch;

   --  ------------------------------
   --  Expire and remove the elements from the front of the expiration
   --  queue until the given date.
   --  ------------------------------
   procedure Expire (Container : in out Map;
                     Date      : in Ada.Calendar.Time) is
   begin
      while Container.First_Expire /= null
        and then Container.First_Expire.Expiration <= Date
      loop
         --  Remove the node directly: we know its access.  Use a local copy
         --  because Remove_Node updates Container.First_Expire (Unlink).
         declare
            Node : Node_Access := Container.First_Expire;
         begin
            Remove_Node (Container, Node);
         end;
      end loop;
   end Expire;

end Util.AVL;
