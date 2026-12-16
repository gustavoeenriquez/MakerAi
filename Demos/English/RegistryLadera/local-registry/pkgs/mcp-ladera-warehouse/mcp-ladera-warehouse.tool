{
  "name": "mcp-ladera-warehouse",
  "description": "Cafe La Ladera warehouse. Functions: inventory (kilos in stock of a coffee) and wholesale_price (price of an order by kilos).",
  "version": "1.0.0",
  "category": "business",
  "inputSchema": {
    "type": "object",
    "properties": {
      "coffee": { "type": "string", "description": "Name of the coffee, for example Huila Reserve" },
      "kilos": { "type": "integer", "description": "Kilos of the order (wholesale_price only)" }
    },
    "required": ["coffee"]
  }
}
