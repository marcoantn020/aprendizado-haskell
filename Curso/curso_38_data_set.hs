import qualified Data.Set as Set

text = "edcbaedcba"
mylist = [123,123,125,126,96,96]
mySet = Set.fromList mylist

list1 = [1,2,3,5]
list2 = [7,8,5,1]

set1 = Set.fromList list1
set2 = Set.fromList list2

mySet' = Set.intersection set1 set2
mySet1 = Set.difference set1 set2