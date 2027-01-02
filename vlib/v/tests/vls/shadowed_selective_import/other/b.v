module other

import colors { Item }

pub fn show(item Item) string {
	other := Item{}
	return item.k + other.k + Item.make().k
}
