module other

import net.urllib { URL }
import value as renamed { Color, Item }

type Address = URL | string

struct Link {
	url  ?URL
	item Item
}

fn make_url() !(URL, int) {
	return urllib.parse('http://host.com/path')!, 1
}

fn make_renamed() (Item, Color) {
	return Item{}, Color.green
}

// show_renamed_import uses types of modules that have another name or a longer path in this file.
pub fn show_renamed_import() !string {
	url, _ := make_url()!
	mut out := []string{}
	address := Address(url)
	if address is URL {
		out << address.host
	}
	match address {
		URL { out << address.path }
		string { out << address }
	}
	link := Link{
		url: url
	}
	if found := link.url {
		out << found.scheme
	}
	item, color := make_renamed()
	out << item.k + color.str() + link.item.k + Item.make().k
	local, _ := make_pair()
	out << local.k.str()
	out << (if color == Color.green { 'same' } else { 'other' })
	return out.join(' ')
}
