/*
 * Enhanced Post Processing Tool (EPPT) Copyright (c) 2019.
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

import java.util.Collections;
import java.util.HashMap;
import java.util.Map;
import java.util.logging.Level;
import java.util.logging.Logger;

import net.sf.jasperreports.data.DataAdapter;
import net.sf.jasperreports.data.DataAdapterContributorFactory;
import net.sf.jasperreports.data.DataAdapterService;
import net.sf.jasperreports.data.DataFile;
import net.sf.jasperreports.data.RepositoryDataLocation;
import net.sf.jasperreports.data.xml.RemoteXmlDataAdapter;
import net.sf.jasperreports.data.xml.XmlDataAdapter;
import net.sf.jasperreports.data.xml.XmlDataAdapterService;
import net.sf.jasperreports.engine.JRException;
import net.sf.jasperreports.engine.ParameterContributorContext;
import net.sf.jasperreports.engine.SimpleJasperReportsContext;
import org.w3c.dom.Document;

/**
 * Makes every report/subreport that declares an XML data adapter share one parsed DOM per data file.
 * <p>
 * By default Jasper's {@link XmlDataAdapterService} re-reads and re-parses the whole data file each time a dataset
 * that references the adapter is filled (and replaces any {@code XML_DATA_DOCUMENT} handed down by the parent
 * report). With ~200 templates referencing the adapter that multiplies the memory needed for large EPPT XML files.
 * <p>
 * Register an instance per report run (the cache lives and dies with the instance) with
 * {@link #register(net.sf.jasperreports.engine.SimpleJasperReportsContext)}. The cached document is shared, so it
 * is only safe while fills do not run concurrently and nothing modifies the DOM. Jasper's thread-based subreport
 * runner hands off between threads, it does not fill subreports in parallel.
 * <p>
 * Use one instance per report run and do not share it across runs or contexts. Entries are never invalidated (the
 * file's size and modification time are not checked) and the cache key is the adapter's data file location, which is
 * usually relative to the context's repository root. Reusing an instance could return stale data if the file changed
 * between runs, or a wrong document if two contexts have different roots.
 */
public final class CachingXmlDataAdapterServiceFactory implements DataAdapterContributorFactory
{
	private static final Logger LOGGER = Logger.getLogger(CachingXmlDataAdapterServiceFactory.class.getName());

	private final Map<String, Document> documents = new HashMap<>();
	private int parseCount;
	private int hitCount;
	private int uncachedCount;

	/**
	 * Adds this factory ahead of Jasper's default data adapter factories in the context.
	 */
	public void register(SimpleJasperReportsContext context)
	{
		context.setExtensions(DataAdapterContributorFactory.class, Collections.singletonList(this));
	}

	@Override
	public DataAdapterService getDataAdapterService(ParameterContributorContext context, DataAdapter dataAdapter)
	{
		if(dataAdapter instanceof XmlDataAdapter && !(dataAdapter instanceof RemoteXmlDataAdapter))
		{
			return new CachingXmlDataAdapterService(context, (XmlDataAdapter) dataAdapter);
		}
		// null lets Jasper fall through to its default factories
		return null;
	}

	/**
	 * @return how many times a data file was actually parsed (as opposed to served from the cache)
	 */
	public synchronized int getParseCount()
	{
		return parseCount;
	}

	public synchronized int getHitCount()
	{
		return hitCount;
	}

	public synchronized int getEntryCount()
	{
		return documents.size();
	}

	/**
	 * @return a one-line summary for logging, e.g. "XML cache: 1 entries, 1 misses (parses), 172 hits, 0 uncached"
	 */
	public synchronized String describeStats()
	{
		return String.format("XML cache: %d entries, %d misses (parses), %d hits, %d uncached loads",
				documents.size(), parseCount, hitCount, uncachedCount);
	}

	private synchronized Document getOrLoad(XmlDataAdapter adapter, Map<String, Object> parameters,
											XmlDocumentLoader loader) throws JRException
	{
		String key = cacheKey(adapter);
		if(key == null)
		{
			uncachedCount++;
			LOGGER.log(Level.FINE, "XML cache BYPASS (data file is not a repository location): {0}", adapter.getDataFile());
			return loader.load(adapter, parameters);
		}
		Document document = documents.get(key);
		if(document == null)
		{
			long start = System.nanoTime();
			document = loader.load(adapter, parameters);
			documents.put(key, document);
			parseCount++;
			LOGGER.log(Level.INFO, "XML cache MISS: parsed and cached {0} in {1} ms (document@{2}, {3} entries)",
					new Object[]{key, (System.nanoTime() - start) / 1_000_000L,
							Integer.toHexString(System.identityHashCode(document)), documents.size()});
		}
		else
		{
			hitCount++;
			if(LOGGER.isLoggable(Level.FINE))
			{
				LOGGER.log(Level.FINE, "XML cache HIT: {0} (document@{1}, hit #{2}, {3} entries)",
						new Object[]{key, Integer.toHexString(System.identityHashCode(document)), hitCount, documents.size()});
			}
		}
		return document;
	}

	/**
	 * Only repository data locations are cached; anything else is loaded normally every time.
	 */
	private static String cacheKey(XmlDataAdapter adapter)
	{
		DataFile dataFile = adapter.getDataFile();
		if(dataFile instanceof RepositoryDataLocation)
		{
			return ((RepositoryDataLocation) dataFile).getLocation() + "|namespaceAware=" + adapter.isNamespaceAware();
		}
		return null;
	}

	@FunctionalInterface
	private interface XmlDocumentLoader
	{
		Document load(XmlDataAdapter adapter, Map<String, Object> parameters) throws JRException;
	}

	private final class CachingXmlDataAdapterService extends XmlDataAdapterService
	{
		private CachingXmlDataAdapterService(ParameterContributorContext context, XmlDataAdapter dataAdapter)
		{
			super(context, dataAdapter);
		}

		@Override
		protected Document loadDataDocument(XmlDataAdapter xmlDataAdapter, Map<String, Object> parameters)
				throws JRException
		{
			return getOrLoad(xmlDataAdapter, parameters, super::loadDataDocument);
		}
	}
}
