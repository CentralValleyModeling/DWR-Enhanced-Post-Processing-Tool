/*
 * Enhanced Post Processing Tool (EPPT) Copyright (c) 2026.
 *
 * EPPT is copyrighted by the State of California, Department of Water Resources. It is licensed
 * under the GNU General Public License, version 2. This means it can be
 * copied, distributed, and modified freely, but you may not restrict others
 * in their ability to copy, distribute, and modify it. See the license below
 * for more details.
 *
 * GNU General Public License
 */

package gov.ca.water.eppt.jasperengine;

import java.io.ByteArrayInputStream;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.sql.Connection;
import java.util.Collections;
import java.util.HashMap;
import java.util.Map;
import java.util.concurrent.atomic.AtomicInteger;

import net.sf.jasperreports.data.DataAdapter;
import net.sf.jasperreports.data.DataAdapterContributorFactory;
import net.sf.jasperreports.data.DataAdapterService;
import net.sf.jasperreports.data.xml.XmlDataAdapter;
import net.sf.jasperreports.data.xml.XmlDataAdapterService;
import net.sf.jasperreports.engine.JRException;
import net.sf.jasperreports.engine.JasperCompileManager;
import net.sf.jasperreports.engine.JasperFillManager;
import net.sf.jasperreports.engine.JasperPrint;
import net.sf.jasperreports.engine.JasperReport;
import net.sf.jasperreports.engine.ParameterContributorContext;
import net.sf.jasperreports.engine.SimpleJasperReportsContext;
import net.sf.jasperreports.repo.FileRepositoryPersistenceServiceFactory;
import net.sf.jasperreports.repo.FileRepositoryService;
import net.sf.jasperreports.repo.PersistenceServiceFactory;
import net.sf.jasperreports.repo.RepositoryService;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.w3c.dom.Document;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Verifies that data adapter based reports (like the QAQC templates, which declare the same
 * {@code net.sf.jasperreports.data.adapter} on the main report and on every subreport) parse the XML only once
 * when {@link CachingXmlDataAdapterServiceFactory} is registered.
 */
class TestCachingXmlDataAdapterServiceFactory
{
	private static final int ROWS = 5;

	private static final String ADAPTER = "<xmlDataAdapter class=\"net.sf.jasperreports.data.xml.XmlDataAdapterImpl\">"
			+ "<name>Test</name>"
			+ "<dataFile xmlns:xsi=\"http://www.w3.org/2001/XMLSchema-instance\" xsi:type=\"repositoryDataLocation\">"
			+ "<location>data.xml</location></dataFile>"
			+ "<useConnection>true</useConnection><namespaceAware>true</namespaceAware><selectExpression/>"
			+ "</xmlDataAdapter>";

	private static final String HEADER = "<jasperReport xmlns=\"http://jasperreports.sourceforge.net/jasperreports\" "
			+ "name=\"%s\" pageWidth=\"595\" pageHeight=\"842\" columnWidth=\"555\" leftMargin=\"20\" "
			+ "rightMargin=\"20\" topMargin=\"20\" bottomMargin=\"20\">"
			+ "<property name=\"net.sf.jasperreports.data.adapter\" value=\"adapter.xml\"/>"
			+ "<parameter name=\"XML_DATA_DOCUMENT\" class=\"org.w3c.dom.Document\" isForPrompting=\"false\"/>"
			+ "<parameter name=\"SUB\" class=\"net.sf.jasperreports.engine.JasperReport\" isForPrompting=\"false\"/>"
			+ "<queryString language=\"XPath\"><![CDATA[/root/item]]></queryString>"
			+ "<field name=\"v\" class=\"java.lang.String\"><fieldDescription><![CDATA[.]]></fieldDescription></field>";

	private static final String SUB_REPORT = String.format(HEADER, "sub")
			+ "<detail><band height=\"20\"><textField><reportElement x=\"0\" y=\"0\" width=\"100\" height=\"20\"/>"
			+ "<textElement/><textFieldExpression><![CDATA[$F{v}]]></textFieldExpression></textField></band></detail>"
			+ "</jasperReport>";

	// every row of the main report embeds the subreport, so the subreport is filled ROWS times
	private static final String MAIN_REPORT = String.format(HEADER, "main")
			+ "<detail><band height=\"20\"><subreport><reportElement x=\"0\" y=\"0\" width=\"100\" height=\"20\"/>"
			+ "<connectionExpression><![CDATA[$P{REPORT_CONNECTION}]]></connectionExpression>"
			+ "<subreportExpression><![CDATA[$P{SUB}]]></subreportExpression></subreport></band></detail>"
			+ "</jasperReport>";

	@Test
	void withoutCacheEveryFillParsesTheXmlAgain(@TempDir Path dir) throws Exception
	{
		AtomicInteger parses = new AtomicInteger();
		SimpleJasperReportsContext context = createContext(dir);
		context.setExtensions(DataAdapterContributorFactory.class,
				Collections.singletonList(new CountingFactory(parses)));

		JasperPrint print = fill(context);

		assertTrue(!print.getPages().isEmpty(), "report should have produced content");
		// main report + one per subreport fill
		assertEquals(1 + ROWS, parses.get(), "baseline Jasper behaviour is to parse for every fill");
	}

	@Test
	void withCacheTheXmlIsParsedOnce(@TempDir Path dir) throws Exception
	{
		SimpleJasperReportsContext context = createContext(dir);
		CachingXmlDataAdapterServiceFactory cache = new CachingXmlDataAdapterServiceFactory();
		cache.register(context);

		JasperPrint print = fill(context);

		assertTrue(!print.getPages().isEmpty(), "report should have produced content");
		assertEquals(1, cache.getParseCount(), "main report and all subreport fills must share one parsed document");
		assertEquals(1, cache.getEntryCount());
		assertEquals(ROWS, cache.getHitCount(), "main report parses (miss); each of the subreport fills is a hit");
		assertTrue(cache.describeStats().contains("1 entries, 1 misses"), cache.describeStats());
	}

	@Test
	void cachedDocumentIsTheSameInstance(@TempDir Path dir) throws Exception
	{
		SimpleJasperReportsContext context = createContext(dir);
		CachingXmlDataAdapterServiceFactory cache = new CachingXmlDataAdapterServiceFactory();
		cache.register(context);
		XmlDataAdapter adapter = loadAdapter(context);

		Map<String, Object> first = new HashMap<>();
		Map<String, Object> second = new HashMap<>();
		contribute(context, cache, adapter, first);
		contribute(context, cache, adapter, second);

		Document document = (Document) first.get("XML_DATA_DOCUMENT");
		assertSame(document, second.get("XML_DATA_DOCUMENT"));
		assertEquals(ROWS, document.getElementsByTagName("item").getLength());
		assertEquals(1, cache.getParseCount());
	}

	private static void contribute(SimpleJasperReportsContext context, CachingXmlDataAdapterServiceFactory factory,
								   XmlDataAdapter adapter, Map<String, Object> parameters) throws JRException
	{
		DataAdapterService service = factory.getDataAdapterService(
				new ParameterContributorContext(context, null, parameters), adapter);
		service.contributeParameters(parameters);
	}

	private static XmlDataAdapter loadAdapter(SimpleJasperReportsContext context) throws JRException
	{
		return (XmlDataAdapter) net.sf.jasperreports.repo.RepositoryUtil.getInstance(context)
				.getResourceFromLocation("adapter.xml", net.sf.jasperreports.repo.DataAdapterResource.class)
				.getDataAdapter();
	}

	private static JasperPrint fill(SimpleJasperReportsContext context) throws JRException
	{
		JasperReport sub = JasperCompileManager.getInstance(context)
				.compile(new ByteArrayInputStream(SUB_REPORT.getBytes(StandardCharsets.UTF_8)));
		JasperReport main = JasperCompileManager.getInstance(context)
				.compile(new ByteArrayInputStream(MAIN_REPORT.getBytes(StandardCharsets.UTF_8)));
		Map<String, Object> parameters = new HashMap<>();
		parameters.put("SUB", sub);
		return JasperFillManager.getInstance(context).fill(main, parameters, (Connection) null);
	}

	private static SimpleJasperReportsContext createContext(Path dir) throws IOException
	{
		StringBuilder items = new StringBuilder("<root>");
		for(int i = 0; i < ROWS; i++)
		{
			items.append("<item>row").append(i).append("</item>");
		}
		items.append("</root>");
		Files.write(dir.resolve("data.xml"), items.toString().getBytes(StandardCharsets.UTF_8));
		Files.write(dir.resolve("adapter.xml"), ADAPTER.getBytes(StandardCharsets.UTF_8));

		SimpleJasperReportsContext context = new SimpleJasperReportsContext();
		context.setExtensions(RepositoryService.class,
				Collections.singletonList(new FileRepositoryService(context, dir.toString(), true)));
		context.setExtensions(PersistenceServiceFactory.class,
				Collections.singletonList(FileRepositoryPersistenceServiceFactory.getInstance()));
		return context;
	}

	/**
	 * Mirrors Jasper's default XML adapter service but counts how often a document is really loaded.
	 */
	private static final class CountingFactory implements DataAdapterContributorFactory
	{
		private final AtomicInteger parses;

		private CountingFactory(AtomicInteger parses)
		{
			this.parses = parses;
		}

		@Override
		public DataAdapterService getDataAdapterService(ParameterContributorContext context, DataAdapter dataAdapter)
		{
			if(!(dataAdapter instanceof XmlDataAdapter))
			{
				return null;
			}
			return new XmlDataAdapterService(context, (XmlDataAdapter) dataAdapter)
			{
				@Override
				protected Document loadDataDocument(XmlDataAdapter adapter, Map<String, Object> parameters)
						throws JRException
				{
					parses.incrementAndGet();
					return super.loadDataDocument(adapter, parameters);
				}
			};
		}
	}
}
